import ConcreteChecks.Evidence.SSAPass.Fixtures
import ConcreteChecks.StageInterfaces.ZSTErasure

/-!
# SSA-pass replay control: another bundle's run (R-0743 step 7d.4, obligations 2 and 3)

An established `ssaPassCorrespondence` fact means `Driver.Slice1.SSAPassExact` between the selected
run's SSA endpoints under every registry (`Certificate.ssaPassCorrespondence_of_admitted`), because
admission accepts a payload only for endpoints that are the registered Slice 1 passes'
(`Certificate.registeredEndpoints`, in `Certificate.ssaFieldsOf`). This control is the case that rule
exists for. `otherRegistry` is the Slice 1 registration of the fixtures (`SSAPass.registry`, same
claims) with its instance replaced by `ZSTErasureControls.otherBundle`, whose SSA passes hand on the
erasure's carrier and leave no work, so its run of `move-chain` violates `SSAPassExact`
(`ZSTErasureControls.otherBundle_notExact`).

`forged` is the producer's guarded receipt (`Produce.lcbOn`) of that run, at the selection and run
replay makes, recording the SSA-pass payload of the run's own endpoints (`bundleFields`: their
fields whatever bundle produced them, the admission rule without `registeredEndpoints`). Replay at
that registry admits against `ssaFieldsOf` of the run, which is `none` there (`otherFields_none`):
every conjunct holds but admission in the certificate's graph (`forged_outcome`), so replay refuses
it by that check alone (`forged_refused`). Against the payload's own fields every conjunct holds, so
reverting exactly the registered-endpoints decision makes this control accept.
-/

namespace ConcreteChecks.Evidence.SSAPass.OtherBundle

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem
open Concrete.Interfaces ConcreteSpec.StageInterface

/-- The other bundle's instance at a Slice 1 key. -/
def otherInstance (backend : BackendKind) (route : Route) :
    Driver.ExecutableInstance ⟨sliceOne, backend, route⟩ :=
  ⟨fun p => StageInterfaces.ZSTErasureControls.otherBundle p.val⟩

/-- The other bundle's instance at every Slice 1 key; every other slice is refused. -/
def selectOther (key : Driver.InstanceKey) : Except Refusal (Driver.ExecutableInstance key) :=
  match key with
  | ⟨slice, backend, route⟩ =>
    if h : slice = sliceOne then by subst h; exact .ok (otherInstance backend route)
    else .error (.internal "no other-bundle instance outside Slice 1")

/-- The fixtures' Slice 1 registration with the other bundle's instance: the same claims. -/
def otherRegistry : ClaimRegistry := { SSAPass.registry with select := selectOther }

/-- The fields of a Slice 1 run's own SSA endpoints, whatever bundle produced them: `ssaFieldsOf`
without the registered-endpoints decision. -/
def bundleFields {slice : Slice} {profile : Interfaces.Profile} (passes : Passes slice profile)
    (c : Driver.Carriers slice profile) : SSAFields :=
  if slice = sliceOne then
    match (Interfaces.registry passes).buildSSA.run c.memory with
    | .ok built =>
      match (Interfaces.registry passes).ssaPasses.run built with
      | .ok passed => Driver.Slice1.runFields ssaDigest built passed
      | .error _ => none
    | .error _ => none
  else none

/-- The fields replay admits against at the other registry's selection and run of the build. -/
def otherFields : SSAFields :=
  match Driver.selectClaim otherRegistry build.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim with
  | .error _ => none
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) build.route
        (build.input.stageSourceFor build.slice) with
    | some (.ok c) => ssaFieldsOf (sel.inst.passes sel.profile) c
    | _ => none

/-- The producer's guarded receipt of the other registry's run of the build, recording the run's own
endpoints' fields (`bundleFields`). -/
def forged : Option Receipt :=
  match Driver.selectClaim otherRegistry build.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim with
  | .error _ => none
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) build.route
        (build.input.stageSourceFor build.slice) with
    | some (.ok c) => Produce.lcbOn build claim profile (lcbPins .x86_64Linux) c.bir c.output (bundleFields (sel.inst.passes sel.profile) c)
    | _ => none

/-- **What the checked term decides of the forged receipt** at the other registry: the conjuncts of
`outcome` at the fields replay admits against (`Produce.lcbOn_check_recorded`). -/
theorem forged_check {r : Receipt} (recorded : forged = some r) :
    Replay.check otherRegistry ⟨build, Records.receiptFile.encode r⟩ =
      (outcome env native.executable otherFields r).all id := by
  unfold forged at recorded
  unfold otherFields
  split at recorded
  · cases recorded
  rename_i sel selected
  split at recorded
  case h_2 => cases recorded
  rename_i c sparse
  obtain ⟨-, hashed, decided⟩ := Produce.lcbOn_check_recorded selected sparse recorded
  rw [decided (Replay.Regraphs.of_same hashed rfl rfl), outcome_all]
  rfl

set_option maxRecDepth 100000

/-- At the other registry's run, replay admits against no fields: the run's endpoints are not the
registered passes'. -/
theorem otherFields_none : otherFields = none := by decide +kernel

/-- **Every conjunct holds but admission in the certificate's graph**, against the fields replay
admits against (none); against the payload's own fields (`graphFields` of the recorded graph, which
are `bundleFields` of the run) every conjunct holds. -/
theorem forged_outcome :
    forged.map (fun r => (outcome env native.executable none r,
        outcome env native.executable (graphFields r.certificate.evidenceGraph) r)) =
      some ([true, true, true, true, true, true, true, false, true],
        [true, true, true, true, true, true, true, true, true]) := by
  decide +kernel

/-- **The checked term refuses it**, by admission in the certificate's graph alone. -/
theorem forged_refused : forged.map (fun r => Replay.check otherRegistry ⟨build, Records.receiptFile.encode r⟩) =
    some false := by
  cases recorded : forged with
  | none => have evaluated := forged_outcome; rw [recorded] at evaluated; cases evaluated
  | some r =>
    have evaluated := forged_outcome
    rw [recorded, Option.map_some, Option.some.injEq, Prod.mk.injEq] at evaluated
    rw [Option.map_some, forged_check recorded, otherFields_none, evaluated.1]
    rfl

end ConcreteChecks.Evidence.SSAPass.OtherBundle
