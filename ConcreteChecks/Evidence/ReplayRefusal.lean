import Concrete.Evidence.Produce
import ConcreteChecks.Evidence.Fixture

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
part of the term, so that only the replay of the refusal (`Replay.replayRefusal`) refuses it. The
previous record format's control writes the producer's certificate of a third build (an unused
binding, refused by Core at a position) in format `2`'s shape, the produced tree with its positional
refusal's subtree rewritten.
-/

namespace ConcreteChecks.Evidence.ReplayRefusal

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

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

-- An earlier record format (`1`) is refused; every other field is the produced certificate's.
example : Records.format = 3 ∧ sharedCertificate.schemaVersion = 3 ∧
    replay shared { sharedCertificate with schemaVersion := 1 } = false := by
  decide +kernel

/-! ## The previous record format

Format `2` wrote a positional admission refusal (`Admission.Refusal.atPosition`) as its position
and reason; format `3` writes its locus between them (`Records.format`). A format-`2` record has two
boundaries, each refusing it on its own, and one assertion each: the decoder refuses the old shape
whatever the number it records, and the format check refuses the number in the new shape. -/

/-- A program Core refuses at a position: its binding `x` is never used. -/
private def unusedInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/unused.con" r#"fn main() -> u8 { let x: u8 = 42; return 0; }"#.toUTF8).toOption.get
    (by rfl)

private def unused : Replay.RefusalBuildInputs := build unusedInput none

private theorem unusedProduced : (Produce.refusal unused).isSome = true := by decide +kernel

/-- The producer's certificate of that refusal. -/
private def unusedCertificate : RefusalCertificate := (Produce.refusal unused).get unusedProduced

/-- The positional admission refusal a refusal records, if it records one. -/
private def positional : Refusal → Option ConcreteSpec.Admission.Refusal
  | .source (.core _ _ _ r@(.atPosition ..)) | .missingLocation r@(.atPosition ..) => some r
  | _ => none

/-- Format `2`'s tree of an admission refusal: a positional refusal without its locus. -/
private def formatTwoTree : ConcreteSpec.Admission.Refusal → Wire.Tree
  | .atPosition p _ r =>
    Wire.Canonical.toTree (α := (Nat × ConcreteSpec.Name) ⊕ (Nat × ConcreteSpec.Name × ConcreteSpec.Name) ⊕
      (Nat × ConcreteSpec.Name) ⊕ (Nat × ConcreteSpec.Admission.Reason)) (.inr (.inr (.inr (p, r))))
  | r => Wire.Canonical.toTree r

mutual
/-- `t` with every subtree written as `old` replaced by `new`. -/
private def swap (old new : Wire.Tree) : Wire.Tree → Wire.Tree
  | .node tag children =>
    if (Wire.Tree.node tag children).encode == old.encode then new else .node tag (swapAll old new children)
  | t => if t.encode == old.encode then new else t
private def swapAll (old new : Wire.Tree) : List Wire.Tree → List Wire.Tree
  | [] => []
  | t :: ts => swap old new t :: swapAll old new ts
end

/-- The produced certificate at number `2`, in the new shape. -/
private def formatTwoCertificate : RefusalCertificate := { unusedCertificate with schemaVersion := 2 }

/-- The produced certificate in format `2`: its number `2`, its positional refusal in format `2`'s
shape, framed as a record file (`Records.file`). -/
private def formatTwoFile : Option (List UInt8) :=
  (positional unusedCertificate.refusal).map fun r =>
    (Records.file Wire.Tree.codec).encode (swap (Wire.Canonical.toTree r) (formatTwoTree r)
      (Wire.Canonical.toTree formatTwoCertificate))

-- **The decoder.** The producer's certificate records a positional refusal, which it replays; the
-- format-`2` file differs from the file of the same certificate at number `2` in the new shape, is
-- within the record limits, and does not decode (`Records.refusalFile.read`), so the checked term
-- refuses it. The assertion reads no check of `Replay.RefusalChecks`.
example : (positional unusedCertificate.refusal).isSome = true ∧ replay unused unusedCertificate = true ∧
    formatTwoFile.map (fun f => decide (f ≠ Records.refusalFile.encode formatTwoCertificate)) = some true ∧
    formatTwoFile.map Records.within = some true ∧
    formatTwoFile.map (fun f => (Records.refusalFile.read f).isNone) = some true ∧
    formatTwoFile.map (fun f => Replay.checkRefusal ⟨unused, f⟩) = some false := by
  decide +kernel

-- **The format check.** The produced certificate at number `2` in the new shape decodes, is within the
-- limits and replays; of its checks (`Replay.RefusalChecks`) the identity, the evidence graph, the
-- project and the stage selection hold, and only the format (`Records.format`, now `3`) fails, so
-- the checked term refuses it. The assertion reads no decoder refusal.
example : Records.format = 3 ∧
    (Records.refusalFile.read (Records.refusalFile.encode formatTwoCertificate)).isSome = true ∧
    Records.within (Records.refusalFile.encode formatTwoCertificate) = true ∧
    Replay.replayRefusal unused.input formatTwoCertificate.stage formatTwoCertificate.refusal = true ∧
    decide (Replay.IdentityChecks unused.env unused.input formatTwoCertificate.identity ∧
      formatTwoCertificate.stage.ProjectMatches unused.manifest formatTwoCertificate.identity.manifest
        formatTwoCertificate.identity.languageRules ∧
      Replay.StageSelected unused formatTwoCertificate.stage) = true ∧
    (Replay.refusalEvidence formatTwoCertificate).map
      (fun d => decide (formatTwoCertificate.evidenceGraph = Replay.refusalGraph d)) = some true ∧
    decide (formatTwoCertificate.schemaVersion = Records.format) = false ∧
    replay unused formatTwoCertificate = false := by
  decide +kernel

end ConcreteChecks.Evidence.ReplayRefusal
