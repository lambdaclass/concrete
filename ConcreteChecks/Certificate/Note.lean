import ConcreteChecks.Certificate.Receipt

/-!
# Certificate controls: Note

Controls of `Concrete.Certificate`: driver-attested replay (`DriverAttestedReplay`) of the
registered build's linked image under the native test models of `Concrete.ImageTheorem.Sanity`.
Unchanged bytes replay. Bytes with an inserted note replay under a process model that ignores
them, and do not replay when they decode the same but change the exit status, when the model
suppresses launch admission, under a policy that admits only the linked bytes, or with stack
adequacy open on both images (refused on admission).

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`. The `returned.inj` of the
exit-status control (`changedByNote`) names main's `ConcreteSpec.Transition.Observation` (#339), as
`Concrete.Certificate` had it.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

open Interfaces in
/-- The registered build's linked image is the image the replay controls start from. -/
example (output : LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) : (registeredBuild output assembly).image = answerImage := rfl

/-- Unchanged published bytes replay. -/
example : DriverAttestedReplay testExecutionPolicy testNative answerImage answerImage := by
  with_unfolding_all
    exact ⟨testAnchor, ⟨rfl, fun _ => Iff.rfl, fun _ => Iff.rfl, fun _ => Iff.rfl,
      fun env _ => (instantRefines _ _ (answerImage, env) (answerImage, env) rfl).1,
      fun env _ => ⟨(instantRefines _ _ (answerImage, env) (answerImage, env) rfl).2, id⟩⟩⟩

private def noteBytes := answerImage ++ "test note".toUTF8

private def changedByNote : TargetReference Unit sampleProfile.target :=
  {testReference with
    decode := fun bytes => some ⟨#[bytes.data[0]?.getD 0]⟩
    process := instant fun (bytes, _) =>
      .returned (if bytes.size == 1 then 42 else 1) ByteArray.empty }

private def noteModels (platform : TargetReference Unit sampleProfile.target) :
    NativeModels Unit sampleProfile platform where
  llvmModule := testNative.llvmModule
  llvmWellFormed := testNative.llvmWellFormed
  lcbBodyAssembly := testNative.lcbBodyAssembly
  lcbAssembly := testNative.lcbAssembly
  objectOperands := testNative.objectOperands
  objects := testNative.objects
  linked := testNative.linked
  loaded := testNative.loaded
  runtime := testNative.runtime
  stackAdequate := testNative.stackAdequate
  launchAdmitted := testNative.launchAdmitted
  osLive := testNative.osLive
  stderrAndExitAvailable := testNative.stderrAndExitAvailable

/-- Altered bytes that decode the same but change the exit status do not replay. -/
example : changedByNote.decode noteBytes = changedByNote.decode answerImage ∧
    ¬ DriverAttestedReplay testExecutionPolicy (noteModels changedByNote) answerImage noteBytes := by
  refine ⟨rfl, ?_⟩
  intro replay
  have ready : RunReady (noteModels changedByNote) noteBytes () := ⟨⟨trivial, trivial⟩, trivial, trivial⟩
  have refines := (replay.2.maximal () ready).1
  have observed : changedByNote.process.observes (noteBytes, ()) (.returned 1 ByteArray.empty) :=
    instantObserves _ _
  obtain ⟨state, finite, returned⟩ := observed
  obtain ⟨_, _, linkedResult, _⟩ := refines.1 state _ finite returned
  have conflict : (42 : UInt8) = 1 := (ConcreteSpec.Transition.Observation.returned.inj linkedResult).1
  exact (by decide : (42 : UInt8) ≠ 1) conflict

/-- Suppressing launch admission in the model cannot make replay vacuous. -/
example : ¬ DriverAttestedReplay testExecutionPolicy (profile := sampleProfile) (platform := changedByNote)
    {noteModels changedByNote with launchAdmitted := fun _ _ => False} answerImage noteBytes := by
  intro replay
  have conflict : False = True := congrFun (congrFun replay.1.2.1 noteBytes) ()
  exact Eq.mpr conflict trivial

private def unchangedByNote : TargetReference Unit sampleProfile.target :=
  { changedByNote with process := testReference.process }

/-- With a process that ignores the inserted bytes, the same insertion replays. -/
example : DriverAttestedReplay testExecutionPolicy (noteModels unchangedByNote) answerImage noteBytes := by
  refine ⟨⟨rfl, rfl, rfl, rfl⟩, ⟨rfl, fun _ => Iff.rfl, fun _ => Iff.rfl, fun _ => Iff.rfl, ?_, ?_⟩⟩
  · intro env _
    exact (instantRefines _ _ (answerImage, env) (noteBytes, env) rfl).1
  · intro env _
    exact ⟨(instantRefines _ _ (answerImage, env) (noteBytes, env) rfl).2,
      fun _ => ⟨_, instantObserves _ (noteBytes, env)⟩⟩

private def linkedOnlyPolicy : ExecutionPolicy Unit :=
  { testExecutionPolicy with launchAdmitted := fun _ bytes _ => bytes = answerImage }

private def linkedOnlyModels : NativeModels Unit sampleProfile changedByNote :=
  { noteModels changedByNote with launchAdmitted := fun bytes _ => bytes = answerImage }

/-- The same verifier policy admits the linked bytes and refuses the altered bytes. -/
example : RunReady linkedOnlyModels answerImage () ∧
    ¬ DriverAttestedReplay linkedOnlyPolicy linkedOnlyModels answerImage noteBytes := by
  have linkedReady : RunReady linkedOnlyModels answerImage () :=
    ⟨⟨trivial, rfl⟩, trivial, trivial⟩
  refine ⟨linkedReady, ?_⟩
  intro replay
  have finalReady := (replay.2.runReady ()).mp linkedReady
  exact (by decide : noteBytes ≠ answerImage) finalReady.1.2

private def unestablishedStackPolicy : ExecutionPolicy Unit :=
  { linkedOnlyPolicy with stackAdequate := fun _ _ _ _ => False }

private def unestablishedStackModels : NativeModels Unit sampleProfile changedByNote :=
  { linkedOnlyModels with stackAdequate := fun _ _ _ => False }

/-- With stack adequacy open on both images, both readiness implications are
vacuous. Replay still rejects the altered bytes on admission alone. -/
example :
    unestablishedStackPolicy.launchAdmitted sampleProfile answerImage () ∧
    ¬ unestablishedStackPolicy.launchAdmitted sampleProfile noteBytes () ∧
    (∀ image env, ¬ LaunchReady unestablishedStackModels image env) ∧
    (∀ image env, ¬ RunReady unestablishedStackModels image env) ∧
    ¬ DriverAttestedReplay unestablishedStackPolicy unestablishedStackModels answerImage noteBytes := by
  have refuses : noteBytes ≠ answerImage := by decide
  refine ⟨rfl, refuses, fun _ _ ready => ready.1, fun _ _ ready => ready.1.1, ?_⟩
  intro replay
  exact refuses ((replay.2.admission ()).mp rfl)

end ConcreteChecks.Certificate
