import Concrete.Driver.Registry
import Concrete.Driver.StackLimit
import Concrete.NativeImage.Arm64Check

/-!
# The stack policy of a linked image

`[policy] max-stack-bytes` bounds the stack of the program `concrete build` publishes
(docs/decisions.md#amendment-2026-12-06-stack-budget, item 3; #interim-2026-12-09-stack-budget, item
5; #interim-2026-12-11-stack-budget, item 4). The bound compared with it is the image's stack demand
(`imageStackDemand`): on aarch64-linux, the window of the certificate the final-image checker
computes from the image's exact bytes and accepts (`NativeImage.Arm64Check.stackDemand`), for
the images of both backends. No other target has a final-image checker, so none of its images has a
bound.

* `imageStackRefusal` is the refusal of one linked image. `imageStackRefusal_eq_none_iff` and
  `imageStackRefusal_eq_some_iff` state exactly when it refuses, with which limit, key and number.
* `targetStackRefusal` is the refusal of a target without a checker, before any native job. It is
  `imageStackRefusal` of every image of that target (`targetStackRefusal_eq`), so waiting for the link
  could not change it. The ruling of 2026-12-11, item 1, places the refusal "before any native
  job"; item 4 replaces that placement only where the decoder gives a bound.
* **Without the key.** Item 2 of the 2026-12-06 amendment makes the default limit 8 MiB
  (`productionImageStackBytes`) and item 2 of the 2026-12-11 ruling exempts a manifest without the
  key until the decoder lands. Where a bound exists the default holds of it, by
  `imageStackDemand_le_default`: the checker accepts no window above 128 KiB. So no image with a bound
  exceeds the default, and no run-time comparison with it is made. Where no bound exists the image
  is built and its fact says `notEstablished`; refusing it would stop every x86_64-linux and
  aarch64-macos build. That last choice is this module's reading of the records, not a ruling.

The bound is a fact about the image's bytes under the model the checker uses, not a claim that the
image is correct for the source.
-/

namespace Concrete.Driver

open Concrete.Backend Concrete.NativeImage
open ConcreteSpec.Project (Manifest.ByteSpan)

/-- Whether a target has a final-image checker. -/
def checksImages : LCB.Target → Bool
  | .aarch64Linux => true
  | .x86_64Linux | .aarch64Macos => false

/-- **The stack demand of a linked image**, in bytes, from its exact bytes: the final-image checker's
(`Arm64Check.stackDemand`) on aarch64-linux, `none` when the checker does not accept the image and on
a target without a checker. It is the registered native reference's demand
(`Native.imageStackDemand_eq_reference`). -/
def imageStackDemand (target : LCB.Target) (image : ByteArray) : Option Nat :=
  if checksImages target then Arm64Check.stackDemand image else none

/-- The checker accepts no window above `LinuxEntry.stackExpand`. -/
private theorem check_window {bytes : Elf64.LEBytes} {cert : Arm64Check.Certificate}
    (ok : Arm64Check.check bytes cert = true) : cert.window ≤ LinuxEntry.stackExpand := by
  have first := List.all_eq_true.mp ok Elf64.aarch64Linux (by simp [Elf64.arm64Profiles])
  split at first
  · simp only [Arm64Check.checkWith, Bool.and_eq_true, decide_eq_true_eq] at first
    exact first.1.1.1.1.2
  · cases first

/-- **Every demand is within the default limit**: the checker accepts no window above
`LinuxEntry.stackExpand`, 128 KiB. -/
theorem imageStackDemand_le_default {target : LCB.Target} {image : ByteArray} {demand : Nat}
    (h : imageStackDemand target image = some demand) : demand ≤ productionImageStackBytes := by
  unfold imageStackDemand at h
  split at h
  · obtain ⟨cert, -, ok, rfl⟩ := Arm64Check.stackDemand_spec (bytes := .ofByteArray image)
      (fun i => (Elf64.LEBytes.get_ofByteArray image i).symm) h
    exact Nat.le_trans (check_window ok) (by decide)
  · cases h

/-- Why an image of `target` does not meet `limit`, `none` when its demand is established and at most
`limit`. -/
def stackShortfall (target : LCB.Target) (limit : Nat) (image : ByteArray) : Option StackShortfall :=
  if checksImages target then
    match imageStackDemand target image with
    | some demand => if demand ≤ limit then none else some (.exceeds demand)
    | none => some .notAccepted
  else some (.noChecker target)

/-- **The stack-policy refusal of one linked image** of `backend` at `target`, under the project
manifest: the limit and its key are the manifest's, the demand is the image's. -/
def imageStackRefusal (manifest : Option ByteArray) (target : LCB.Target)
    (backend : Interfaces.BackendKind) (image : ByteArray) : Option Refusal :=
  (Project.stackLimitAt? manifest).bind fun (limit, key) =>
    (stackShortfall target limit image).map fun shortfall =>
      .stackBudget backend.displayName shortfall limit key

/-- **The stack-policy refusal of a target without a final-image checker**, before any native job: a
manifest that sets the limit asks for a bound no image of the target has. -/
def targetStackRefusal (manifest : Option ByteArray) (target : LCB.Target)
    (backend : Interfaces.BackendKind) : Option Refusal :=
  if checksImages target then none
  else (Project.stackLimitAt? manifest).map fun (limit, key) =>
    .stackBudget backend.displayName (.noChecker target) limit key

theorem stackShortfall_eq_none_iff {target : LCB.Target} {limit : Nat} {image : ByteArray} :
    stackShortfall target limit image = none ↔
      ∃ demand, imageStackDemand target image = some demand ∧ demand ≤ limit := by
  unfold stackShortfall
  cases checks : checksImages target with
  | false => simp [imageStackDemand, checks]
  | true => cases imageStackDemand target image <;> simp

theorem stackShortfall_eq_some_iff {target : LCB.Target} {limit : Nat} {image : ByteArray}
    {shortfall : StackShortfall} :
    stackShortfall target limit image = some shortfall ↔
      (∃ demand, imageStackDemand target image = some demand ∧ limit < demand ∧
        shortfall = .exceeds demand) ∨
      (checksImages target = true ∧ imageStackDemand target image = none ∧ shortfall = .notAccepted) ∨
      (checksImages target = false ∧ shortfall = .noChecker target) := by
  unfold stackShortfall
  cases checks : checksImages target with
  | false => simp [imageStackDemand, checks, eq_comm]
  | true =>
    cases imageStackDemand target image with
    | none => simp [eq_comm]
    | some demand =>
      by_cases fits : demand ≤ limit
      · simp [fits, Nat.not_lt.mpr fits]
      · simp [fits, Nat.lt_of_not_le fits, eq_comm]

/-- **When one image is not refused**: the project sets no limit, or the image's demand is established
and at most the limit the project resolves to. -/
theorem imageStackRefusal_eq_none_iff {manifest : Option ByteArray} {resolution : Project.Resolution}
    (resolved : Project.resolve manifest = .ok resolution) {target : LCB.Target}
    {backend : Interfaces.BackendKind} {image : ByteArray} :
    imageStackRefusal manifest target backend image = none ↔
      ∀ limit, resolution.settings.maxStackBytes = some limit →
        ∃ demand, imageStackDemand target image = some demand ∧ demand ≤ limit := by
  rw [← Project.stackLimitAt?_limit resolved]
  unfold imageStackRefusal
  cases Project.stackLimitAt? manifest with
  | none => simp
  | some found => simp [stackShortfall_eq_none_iff]

/-- **When one image is refused, and what the refusal says**: exactly when the project sets a limit
and the image's demand is above it (the number reported is the image's demand), or the target's checker
does not accept the image, or the target has no checker. The limit is the one the project resolves to,
and the key cited is that assignment's. -/
theorem imageStackRefusal_eq_some_iff {manifest : Option ByteArray} {resolution : Project.Resolution}
    (resolved : Project.resolve manifest = .ok resolution) {target : LCB.Target}
    {backend : Interfaces.BackendKind} {image : ByteArray} {refusal : Refusal} :
    imageStackRefusal manifest target backend image = some refusal ↔
      ∃ limit key shortfall, resolution.settings.maxStackBytes = some limit ∧
        Project.stackLimitAt? manifest = some (limit, key) ∧
        refusal = .stackBudget backend.displayName shortfall limit key ∧
        ((∃ demand, imageStackDemand target image = some demand ∧ limit < demand ∧
            shortfall = .exceeds demand) ∨
          (checksImages target = true ∧ imageStackDemand target image = none ∧
            shortfall = .notAccepted) ∨
          (checksImages target = false ∧ shortfall = .noChecker target)) := by
  rw [← Project.stackLimitAt?_limit resolved]
  unfold imageStackRefusal
  cases Project.stackLimitAt? manifest with
  | none => simp
  | some found =>
    obtain ⟨limit, key⟩ := found
    simp only [Option.bind_some, Option.map_eq_some_iff, stackShortfall_eq_some_iff, Option.map_some,
      Option.some.injEq, Prod.mk.injEq]
    constructor
    · rintro ⟨shortfall, why, rfl⟩
      exact ⟨limit, key, shortfall, rfl, ⟨rfl, rfl⟩, rfl, why⟩
    · rintro ⟨_, _, shortfall, rfl, ⟨-, rfl⟩, rfl, why⟩
      exact ⟨shortfall, why, rfl⟩

/-- The refusal before the native jobs is the one every image of the target would get. -/
theorem targetStackRefusal_eq {target : LCB.Target} (none : checksImages target = false)
    (manifest : Option ByteArray) (backend : Interfaces.BackendKind) (image : ByteArray) :
    targetStackRefusal manifest target backend = imageStackRefusal manifest target backend image := by
  unfold targetStackRefusal imageStackRefusal stackShortfall
  cases Project.stackLimitAt? manifest <;> simp [none]

/-- **When a build is refused before its native jobs**: exactly when the project sets a limit and the
target has no final-image checker. -/
theorem targetStackRefusal_eq_none_iff {manifest : Option ByteArray} {resolution : Project.Resolution}
    (resolved : Project.resolve manifest = .ok resolution) {target : LCB.Target}
    {backend : Interfaces.BackendKind} :
    targetStackRefusal manifest target backend = none ↔
      (checksImages target = true ∨ resolution.settings.maxStackBytes = none) := by
  rw [← Project.stackLimitAt?_limit resolved]
  unfold targetStackRefusal
  cases checksImages target <;> simp

/-- **The stack policy of one backend's build**, given the linked image `concrete build` compares, or
`none` when the target has no checker and the build is refused before its native jobs: the refusal
replay recomputes (`Certificate.RegistryRefusalAt`). On a target with a checker an absent image gives
no refusal, and on a target without one an image gives none, since no such build links one under the
policy. -/
def stackPolicyRefusal (manifest : Option ByteArray) (target : LCB.Target)
    (backend : Interfaces.BackendKind) : Option ByteArray → Option Refusal
  | none => targetStackRefusal manifest target backend
  | some image => if checksImages target then imageStackRefusal manifest target backend image else none

/-- A stack-policy refusal exits 1 with the code `POLICY`, cites `ClauseAccepted@1`, and points at the
key that sets the limit. -/
theorem stackBudget_reported (backend : String) (shortfall : StackShortfall) (limit : Nat)
    (key : Manifest.ByteSpan) :
    (Refusal.stackBudget backend shortfall limit key).exitCode = 1 ∧
      (Refusal.stackBudget backend shortfall limit key).code = "POLICY" ∧
      ∃ rule, (Refusal.stackBudget backend shortfall limit key).reference = some (rule, .manifest key) ∧
        rule.val = ConcreteSpec.Project.clauseRule :=
  ⟨rfl, rfl, _, rfl, rfl⟩

end Concrete.Driver

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- `Concrete.Native.Build` unfolds `stackPolicyRefusal`, so its equation lemmas are realized here.
#guard_msgs (drop info) in #print axioms Concrete.Driver.stackPolicyRefusal.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Driver.stackPolicyRefusal.eq_2
