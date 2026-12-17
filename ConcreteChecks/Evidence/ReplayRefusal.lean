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
previous record format's two controls take the producer's certificate of a third build (an unused
binding, refused by Core at a position) and change either its shape to format `2`'s (the produced
tree with its positional refusal's subtree rewritten and the evidence digest recomputed from that
encoding) or its number to `2`. Format `7`'s control is a record in its shape and number that the
current codec decodes with another meaning: of the checks of the decoded record
(`Replay.RefusalChecks`), only the one of its number refuses it. The whole checked term would refuse it
at the current number too, because the fixture's inputs do not produce that refusal.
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
  ⟨.lcb, .aarch64Macos, input, manifest, env, none⟩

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
  { Driver.productionProfile .lcb .aarch64Macos Driver.productionSSAWork Driver.productionImageStackBytes with
    maxBIRSlots := 0 }

/-- The answer program in single-file mode, which `concrete build` compiles. -/
private def answer : Replay.RefusalBuildInputs := build Sanity.answerInput none

/-- The refusal certificate the producer's recorder writes for the answer program's target phase
at the no-slot profile: it refuses at BIR construction. -/
private def forgedStage : Option RefusalCertificate := Produce.refusalAt answer noSlot

-- The checked term refuses it. The recorded refusal replays at its recorded stage, the record is within
-- the limits, and every check but the stage's selection passes: only the binding of the stage to the
-- verifier's backend and target (`Replay.StageSelected`) refuses it.
example : (forgedStage.map fun c => c.stage matches .target _ .birSlots) = some true ∧
    (forgedStage.map fun c => Replay.replayRefusal answer.input answer.manifest answer.image c.stage c.refusal) = some true ∧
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
    (otherRefusal.map fun c => Replay.replayRefusal shared.input shared.manifest shared.image c.stage c.refusal) = some false ∧
    (otherRefusal.map (replay shared)) = some false := by
  refine ⟨fun c recorded => ?_, by decide +kernel⟩
  obtain ⟨_, _, _, _, _, stage, refusal, -⟩ := Produce.refusalRecord_spec recorded
  exact ⟨stage, refusal⟩

-- An evidence graph other than the one node of the replayed refusal is refused: an
-- empty graph, and the produced node with another evidence digest.
example : replay shared { sharedCertificate with evidenceGraph := [] } = false ∧
    replay shared { sharedCertificate with evidenceGraph := Replay.refusalGraph sharedCertificate.stage (fixture .evidence 9) } = false := by
  decide +kernel

/-- The certificate with its refusal evidence marked as checked by compiled code and nothing else changed. -/
private def compiledTag (c : RefusalCertificate) : RefusalCertificate :=
  { c with evidenceGraph := c.evidenceGraph.map fun n =>
      { n with evidence := match n.evidence with | .kernelChecked d => .compilerChecked d | e => e } }

-- Only the evidence tag: the kernel evaluates the replay of a source-stage and of a target-phase refusal, so
-- the producer marks them `kernelChecked`, and each is refused when marked `compilerChecked`. Every other
-- check passes, and so does the replay.
example : [(shared, sharedCertificate), (target, targetCertificate)].all (fun (i, c) =>
    (c.evidenceGraph matches [⟨0, .refusal, .kernelChecked _, []⟩]) && replay i c &&
    Replay.refusalEvidence (compiledTag c) == Replay.refusalEvidence c &&
    Replay.replayRefusal i.input i.manifest i.image c.stage c.refusal &&
    !replay i (compiledTag c)) = true := by
  decide +kernel

-- An earlier record format (`1`) is refused, and so are formats `3` to `9`, whose shared-stage
-- record has the current shape (format `4` adds the `[policy] max-stack-bytes` budget to target stages
-- and pre-link certificates, format `5` changes the encoding of manifest values and schema refusals;
-- one format `6` adds the SSA-pass node of receipts, the other two external premises of the image;
-- format `7` merges the two, format `8` adds the malformed bare manifest value, format `9` the
-- compiler-checked evidence of receipts, and format `10` the stack-policy stage and the budget in the
-- profile instead of beside it, `Records.format`); every other field is the produced
-- certificate's.
example : Records.format = 10 ∧ sharedCertificate.schemaVersion = 10 ∧
    replay shared { sharedCertificate with schemaVersion := 1 } = false ∧
    replay shared { sharedCertificate with schemaVersion := 3 } = false ∧
    replay shared { sharedCertificate with schemaVersion := 4 } = false ∧
    replay shared { sharedCertificate with schemaVersion := 5 } = false ∧
    replay shared { sharedCertificate with schemaVersion := 6 } = false ∧
    replay shared { sharedCertificate with schemaVersion := 7 } = false ∧
    replay shared { sharedCertificate with schemaVersion := 8 } = false ∧
    replay shared { sharedCertificate with schemaVersion := 9 } = false := by
  decide +kernel

-- Replayed in single-file mode, the target-phase certificate of the project is refused: its
-- recorded manifest identity and SSA work limit are the project's.
example : replay { target with manifest := none } targetCertificate = false := by decide +kernel

/-! ## Record format `2`

Format `2` wrote a positional admission refusal (`Admission.Refusal.atPosition`) as its position
and reason; format `3` writes its locus between them, as the current format (`Records.format`) does.
Two controls separate the two boundaries of a format-`2` record, each changing one thing in the producer's certificate: the
shape alone (the current number, the positional refusal in format `2`'s shape, the evidence digest
recomputed from that shape's encoding) is refused by the decoder, and the number alone (number `2`
in the new shape) is refused by the format check. -/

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

/-- A tree in format `2`'s shape: the produced certificate's positional refusal's subtree rewritten. -/
private def formatTwoShape (t : Wire.Tree) : Option Wire.Tree :=
  (positional unusedCertificate.refusal).map fun r => swap (Wire.Canonical.toTree r) (formatTwoTree r) t

/-- The evidence digest of the produced stage and refusal recomputed from their encoding in format
`2`'s shape (as `Replay.refusalEvidence` computes it from the canonical encoding). -/
private def formatTwoEvidence : Option (Digest .evidence) := do
  let t ← formatTwoShape (Wire.Canonical.toTree (unusedCertificate.stage, unusedCertificate.refusal))
  Digest.shaList .evidence t.encode

/-- The produced certificate in format `2`'s shape and nothing else changed: the current number
(`Records.format`), its evidence graph recording the digest recomputed from that shape, and its
positional refusal in that shape, framed as a record file (`Records.file`). -/
private def formatTwoFile : Option (List UInt8) := do
  let d ← formatTwoEvidence
  let t ← formatTwoShape (Wire.Canonical.toTree { unusedCertificate with evidenceGraph := Replay.refusalGraph unusedCertificate.stage d })
  pure ((Records.file Wire.Tree.codec).encode t)

/-- The produced certificate at number `2`, in the new shape. -/
private def formatTwoCertificate : RefusalCertificate := { unusedCertificate with schemaVersion := 2 }

-- **The decoder.** The producer's certificate records a positional refusal at the current number,
-- which it replays; in format `2`'s shape its evidence digest differs from the recorded one and its
-- file from the producer's, is within the record limits, and does not decode
-- (`Records.refusalFile.read`), so the checked term refuses it. The assertion reads no check of
-- `Replay.RefusalChecks`.
example : (positional unusedCertificate.refusal).isSome = true ∧
    unusedCertificate.schemaVersion = Records.format ∧ replay unused unusedCertificate = true ∧
    formatTwoEvidence.map (fun d => decide (some d ≠ Replay.refusalEvidence unusedCertificate)) = some true ∧
    formatTwoFile.map (fun f => decide (f ≠ Records.refusalFile.encode unusedCertificate)) = some true ∧
    formatTwoFile.map Records.within = some true ∧
    formatTwoFile.map (fun f => (Records.refusalFile.read f).isNone) = some true ∧
    formatTwoFile.map (fun f => Replay.checkRefusal ⟨unused, f⟩) = some false := by
  decide +kernel

-- **The format check.** The produced certificate at number `2` in the new shape decodes, is within the
-- limits and replays; of its checks (`Replay.RefusalChecks`) the identity, the evidence graph, the
-- project and the stage selection hold, and only the format (`Records.format`, now `10`) fails, so
-- the checked term refuses it. The assertion reads no decoder refusal.
example : Records.format = 10 ∧
    (Records.refusalFile.read (Records.refusalFile.encode formatTwoCertificate)).isSome = true ∧
    Records.within (Records.refusalFile.encode formatTwoCertificate) = true ∧
    Replay.replayRefusal unused.input unused.manifest unused.image formatTwoCertificate.stage formatTwoCertificate.refusal = true ∧
    decide (Replay.IdentityChecks unused.env unused.input formatTwoCertificate.identity ∧
      formatTwoCertificate.stage.ProjectMatches unused.manifest formatTwoCertificate.identity.manifest
        formatTwoCertificate.identity.languageRules ∧
      Replay.StageSelected unused formatTwoCertificate.stage) = true ∧
    (Replay.refusalEvidence formatTwoCertificate).map
      (fun d => decide (formatTwoCertificate.evidenceGraph = Replay.refusalGraph formatTwoCertificate.stage d)) = some true ∧
    decide (formatTwoCertificate.schemaVersion = Records.format) = false ∧
    replay unused formatTwoCertificate = false := by
  decide +kernel

/-! ## Record format `7`

Format `7` wrote a manifest syntax error as one of three (`malformed`, `depth`, `redefined`); format `8`
writes the malformed bare value between the first two. No build records a manifest refusal (a project
whose manifest does not resolve gets no certificate, `Produce.refusal`), so this record is the
producer's recorder's on such a refusal, rewritten in format `7`'s shape. -/

open ConcreteSpec.Project.Manifest in
/-- Format `7`'s layout of a manifest syntax error. -/
private abbrev FormatSevenError := ByteSpan ⊕ ByteSpan ⊕ (List String × ByteSpan)

/-- `t` with the depth error at bytes `4..8` in format `7`'s shape. -/
private def formatSevenShape : Wire.Tree → Wire.Tree :=
  swap (Wire.Canonical.toTree (ConcreteSpec.Project.Manifest.Error.depth ⟨4, 8⟩))
    (Wire.Canonical.toTree (α := FormatSevenError) (.inr (.inl ⟨4, 8⟩)))

/-- The record file of that depth error in format `7`: its number and shape, and the evidence digest
recomputed from that shape's encoding. -/
private def formatSevenFile : Option (List UInt8) := do
  let c ← Produce.refusalRecord shared .shared (.manifest (.invalid (.depth ⟨4, 8⟩)))
  let d ← Digest.shaList .evidence (formatSevenShape (Wire.Canonical.toTree (c.stage, c.refusal))).encode
  pure ((Records.file Wire.Tree.codec).encode (formatSevenShape
    (Wire.Canonical.toTree { c with schemaVersion := 7, evidenceGraph := Replay.refusalGraph c.stage d })))

-- The current codec decodes that depth error as a malformed bare value, with the number `7`. Every
-- check of the decoded record (`Replay.RefusalChecks`) would pass at the current number, so the format
-- check alone refuses it there, and the checked term refuses the file.
example : (formatSevenFile.bind Records.refusalFile.read).map (fun c => decide (c.schemaVersion = 7) &&
      c.refusal matches .manifest (.invalid (.badValue ⟨4, 8⟩))) = some true ∧
    (formatSevenFile.bind Records.refusalFile.read).map (fun c =>
      decide (Replay.RefusalChecks shared { c with schemaVersion := Records.format })) = some true ∧
    (formatSevenFile.bind Records.refusalFile.read).map (fun c => decide (Replay.RefusalChecks shared c)) =
      some false ∧
    formatSevenFile.map (fun f => Replay.checkRefusal ⟨shared, f⟩) = some false := by
  decide +kernel

end ConcreteChecks.Evidence.ReplayRefusal
