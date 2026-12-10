import Concrete.Evidence.Produce

/-!
# Kernel replay controls: refusal certificates (R-0743 step 7d.4)

The kernel evaluates the refusal producer (`Produce.refusal`) and the checked term
`Replay.checkRefusal` on two builds `concrete build --backend lcb` refuses on `aarch64-macos`:

* a source-phase refusal: `fn main() -> u8 { return 256; }` in single-file mode (the literal does
  not fit `u8`);
* a target-phase refusal: the answer program (`fn main() -> u8 { return 20 + 22; }`) in a project
  whose root manifest sets the SSA work limit to one tick, so the target phase refuses at lowering.

The replay environment is a 32-byte fixture, as in `ConcreteChecks.Evidence.Replay`.
`Produce.refusal_check` covers every input. Each negative control changes one input or one field of
a produced certificate, or records another stage or another refusal through the producer's own recorders
(`Produce.refusalAt`, `Produce.refusalRecord`), and is refused by the kernel's evaluation of
`Replay.checkRefusal`. The control of another refusal at the produced stage also evaluates each
part of the term, so that only the replay of the refusal (`Replay.replayRefusal`) refuses it.
-/

namespace ConcreteChecks.Evidence.ReplayRefusal

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

private def fixture (d : DigestDomain) (b : UInt8) : Digest d := ⟨⟨(List.replicate 32 b).toArray⟩, rfl⟩

private def env : Replay.Environment :=
  ⟨fixture .compiler 1, fixture .spec 2, [], ["fixture execution trust"]⟩

/-- A program whose literal does not fit its type. -/
private def wideInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/wide.con" r#"fn main() -> u8 { return 256; }"#.toUTF8).toOption.get (by rfl)

/-- A root manifest that sets the SSA work limit to one tick. -/
private def tightManifest : ByteArray :=
  "language-rules-version = \"0.1\"\n[budgets]\nssa-work-ticks = 1\n".toUTF8

/-- The verifier's inputs for `concrete build --backend lcb` on `aarch64-macos`. -/
private def build (input : Stages.Input) (manifest : Option ByteArray) : Replay.RefusalBuildInputs :=
  ⟨.lcb, .aarch64Macos, input, manifest, env⟩

private def shared : Replay.RefusalBuildInputs := build wideInput none
private def target : Replay.RefusalBuildInputs := build Sanity.answerInput (some tightManifest)

set_option maxRecDepth 100000

private theorem sharedProduced : (Produce.refusal shared).isSome = true := by decide +kernel
private theorem targetProduced : (Produce.refusal target).isSome = true := by decide +kernel

/-- The produced certificates. -/
private def sharedCertificate : RefusalCertificate := (Produce.refusal shared).get sharedProduced
private def targetCertificate : RefusalCertificate := (Produce.refusal target).get targetProduced

private def replay (i : Replay.RefusalBuildInputs) (c : RefusalCertificate) : Bool :=
  Replay.checkRefusal ⟨i, Records.refusalFile.encode c⟩

/-- **Positive refusal replay, evaluated by the kernel**, at the source phase and at a target-phase
stage (lowering, at the project's SSA work limit of one tick). -/
example : (sharedCertificate.stage matches .shared) ∧ replay shared sharedCertificate = true := by
  decide +kernel

example : (targetCertificate.stage matches .target _ .lowering) ∧ replay target targetCertificate = true := by
  decide +kernel

/-! ## The verifier's backend and target

A target-phase stage records its profile, and the verifier's backend and target select it: a
certificate recording a stage that `concrete build` on the verifier's backend and target does not
select is refused (round 6, agy finding 2: a recorded profile whose BIR slot bound is zero refuses a
program the production build compiles). -/

/-- The LCB profile on `aarch64-macos` with no BIR slot, at the default SSA work limit. -/
private def noSlot : Interfaces.Profile :=
  { Driver.productionProfile .lcb .aarch64Macos Driver.productionSSAWork with maxBIRSlots := 0 }

/-- The answer program in single-file mode, which `concrete build` compiles. -/
private def answer : Replay.RefusalBuildInputs := build Sanity.answerInput none

/-- The refusal certificate the producer's recorder writes for the answer program's target phase
at the no-slot profile: it refuses at BIR construction. -/
private def forgedStage : Option RefusalCertificate := Produce.refusalAt answer noSlot

-- The checked term refuses it. The recorded refusal replays at its recorded stage, the record is within
-- the limits, and every check but the stage's selection passes: only the binding of the stage to the
-- verifier's backend and target (`Replay.StageSelected`) refuses it.
example : (forgedStage.map fun c => c.stage matches .target _ .birSlots) = some true ∧
    (forgedStage.map fun c => Replay.replayRefusal answer.input c.stage c.refusal) = some true ∧
    (forgedStage.map fun c => Records.within (Records.refusalFile.encode c)) = some true ∧
    (forgedStage.map fun c => decide (c.schemaVersion = Records.format ∧
      Replay.IdentityChecks answer.env answer.input c.identity ∧
      c.stage.ProjectMatches answer.manifest c.identity.manifest c.identity.languageRules)) = some true ∧
    (forgedStage.map fun c => decide (Replay.StageSelected answer c.stage)) = some false ∧
    (forgedStage.map (replay answer)) = some false := by
  decide +kernel

-- The target-phase certificate, replayed for `concrete build --backend llvm` on `aarch64-macos`
-- (every other input the same), is refused: its recorded profile is the LCB build's.
example : replay { target with backend := .llvm } targetCertificate = false := by decide +kernel

-- Replayed for `concrete build --backend lcb` on `x86_64-linux` (every other input the same), it is
-- refused: its recorded profile is the `aarch64-macos` build's. A shared-stage refusal selects every
-- backend and target, and is accepted for both.
example : replay { target with target := .x86_64Linux } targetCertificate = false ∧
    replay { shared with target := .x86_64Linux } sharedCertificate = true ∧
    replay { shared with backend := .llvm } sharedCertificate = true := by
  decide +kernel

/-! ## The certificate's fields -/

/-- The refusal certificate the producer's recorder (`Produce.refusalRecord`) writes for another
refusal at the produced certificate's stage: its evidence graph is that refusal's, so it is the
produced certificate with the refusal changed and its evidence recorded for the change. -/
private def otherRefusal : Option RefusalCertificate :=
  Produce.refusalRecord shared sharedCertificate.stage (.internal "another refusal")

-- Another refusal at the same stage does not replay. The checked term refuses it: the record is within
-- the limits and every check of the certificate passes (`Replay.RefusalChecks`: format, identity,
-- the evidence graph of its own stage and refusal, project, stage selection), so only the replay of
-- its refusal at its stage (`Replay.replayRefusal`) refuses it.
example : (∀ c, otherRefusal = some c →
      c.stage = sharedCertificate.stage ∧ c.refusal = .internal "another refusal") ∧
    (otherRefusal.map fun (c : RefusalCertificate) => Records.within (Records.refusalFile.encode c)) = some true ∧
    (otherRefusal.map fun (c : RefusalCertificate) => decide (Replay.RefusalChecks shared c)) = some true ∧
    (otherRefusal.map fun c => Replay.replayRefusal shared.input c.stage c.refusal) = some false ∧
    (otherRefusal.map (replay shared)) = some false := by
  refine ⟨fun c recorded => ?_, by decide +kernel⟩
  obtain ⟨_, _, _, _, stage, refusal, -⟩ := Produce.refusalRecord_spec recorded
  exact ⟨stage, refusal⟩

-- An evidence graph other than the one kernel-checked node of the replayed refusal is refused: an
-- empty graph, and the produced node with another evidence digest.
example : replay shared { sharedCertificate with evidenceGraph := [] } = false ∧
    replay shared { sharedCertificate with evidenceGraph := Replay.refusalGraph (fixture .evidence 9) } = false := by
  decide +kernel

-- The previous record format (`1`) is refused; every other field is the produced certificate's.
example : Records.format = 2 ∧ sharedCertificate.schemaVersion = 2 ∧
    replay shared { sharedCertificate with schemaVersion := 1 } = false := by
  decide +kernel

-- Replayed in single-file mode, the target-phase certificate of the project is refused: its
-- recorded manifest identity and SSA work limit are the project's.
example : replay { target with manifest := none } targetCertificate = false := by decide +kernel

end ConcreteChecks.Evidence.ReplayRefusal
