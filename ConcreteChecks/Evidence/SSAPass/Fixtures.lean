import Concrete.Evidence.Produce
import ConcreteChecks.Evidence.Fixture
import ConcreteChecks.StageInterfaces.ZSTCertificate

/-!
# SSA-pass replay controls: the Slice 1 fixtures (R-0743 step 7d.4)

The producer's receipt of a Slice 1 build and what the checked term decides of the receipts the
controls derive from it (`ConcreteChecks.Evidence.SSAPass`, header). The registration is the Slice 1
registration (`Certificate.slice1Claims`) with an evidence reader that accepts nothing, the program
is `move-chain` (`ZSTCertificate.moveChain`, whose zero-sized roots the registered SSA passes
erase), and the build is on `x86_64-linux`, the compatibility path, where replay assembles no body.

The receipt is the producer's (`Produce.lcbReceipt`), evaluated once by the kernel
(`produced_isSome`). Every derived receipt either keeps its certificate and certificate digest or
is the producer's receipt (`Produce.receipt`) of its certificate with another evidence graph, so it
regraphs the produced receipt (`Replay.Regraphs`), and what the checked term decides of it is the
record limits, its own fields and admission (`Produce.lcbReceipt_check_fields`). The checks are
split into their conjuncts (`outcome`), so a control states which conjunct fails and that the
others hold.
-/

namespace ConcreteChecks.Evidence.SSAPass

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- The Slice 1 registration, with an evidence reader that accepts nothing (replay of an SSA-pass
node reads no evidence digest). -/
def registry : ClaimRegistry := slice1Claims ⟨fun _ _ => False⟩

/-- The checked LCB key of Slice 1. -/
def key : Driver.InstanceKey := ⟨ConcreteSpec.StageInterface.sliceOne, .lcb, .checked⟩

/-- The claim the registration records for the key. -/
def claim : Driver.ClaimId := ((registry.claims key).map (·.claim)).getD ⟨key, .anonymous, 0, 0⟩

/-- The `move-chain` program, loaded. -/
def input : Stages.Input :=
  (Stages.Input.load "move-chain.con" StageInterfaces.ZSTCertificate.moveChain).toOption.get (by rfl)

/-- The replay environment: fixture compiler and specification digests, no replay commands, one
execution-trust entry. -/
def env : Replay.Environment :=
  ⟨fixture .compiler 1, fixture .spec 2, [], ["fixture execution trust"]⟩

/-- The native digests: fixture object, link-input and executable digests. -/
def native : Replay.NativeDigests :=
  ⟨fixture .objectFile 3, fixture .objectFile 4, [fixture .linkInput 5], fixture .executable 7⟩

/-- The verifier's inputs: Slice 1, the checked route, `x86_64-linux`, single-file mode. -/
def build : Replay.BuildInputs :=
  ⟨⟨ConcreteSpec.StageInterface.sliceOne, .checked, .x86_64Linux, input, none, .empty, env, native⟩, .empty⟩

/-- The production LCB profile on `x86_64-linux`, listing the invocations of the LCB plan's fixture
pins (`lcbPins`). -/
def profile : ImageTheorem.Profile :=
  ⟨.x86_64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork,
   (lcbPins .x86_64Linux).map (·.invocation)⟩

/-- The producer's receipt of the build. -/
def produced : Option Receipt := Produce.lcbReceipt registry claim profile (lcbPins .x86_64Linux) build

set_option maxRecDepth 100000

/-- The kernel evaluates the producer on the build: it records a receipt. -/
theorem produced_isSome : produced.isSome = true := by decide +kernel

/-- The produced receipt. Irreducible, so that elaboration never evaluates the producer while
comparing terms; the kernel evaluates it where a control decides a value (`decide +kernel`). -/
@[irreducible] def receipt : Receipt := produced.get produced_isSome

theorem receipt_eq : produced = some receipt := by
  unfold receipt
  exact (Option.some_get produced_isSome).symm

/-- The checked term on the file of receipt `r`, with the verifier's inputs. -/
def replay (r : Receipt) : Bool := Replay.check registry ⟨build, Records.receiptFile.encode r⟩

/-- The fields a certificate graph's one SSA-pass node names, read back: the inverse of the
producer's `Produce.ssaGraph` (`graphFields_ssaGraph`). -/
def graphFields : List EvidenceNode → SSAFields
  | [⟨_, _, .ssaPass p, _⟩] => some p.toFields
  | _ => none

theorem graphFields_ssaGraph (fields : SSAFields) : graphFields (Produce.ssaGraph fields) = fields := by
  cases fields <;> rfl

/-- The SSA-pass fields of the selected run, as the produced receipt's certificate records them
(`replay_regraphed`: the fields the checked term admits against). -/
abbrev fields : SSAFields := graphFields receipt.certificate.evidenceGraph

/-- The produced receipt's certificate digest is its certificate's. -/
theorem receipt_hashed :
    Digest.shaList .preLinkCertificate (Wire.Canonical.encode receipt.certificate) = some receipt.certificateDigest :=
  (Produce.lcbReceipt_check_fields receipt_eq).choose_spec.2.2.1

/-- The conjuncts the checked term decides of a receipt that regraphs a produced one, in order: the
record limits, then `ReceiptFieldChecks` (executable digest, replay commands, execution-trust list,
attestation, the evidence graph, the note digest), then admission in the certificate's graph and in
the receipt's (`Replay.Admits`), against `fields`. -/
def outcome (env : Replay.Environment) (executable : Digest .executable) (fields : SSAFields) (r : Receipt) :
    List Bool :=
  [Records.within (Records.receiptFile.encode r), decide (r.executable = executable),
    decide (r.replay = env.commands), decide (r.executionTrust = env.executionTrust),
    decide (Replay.Attested r), decide (ReceiptGraphChecks r), decide (Replay.NoteDigestChecks r .lcb),
    decide (SSAPassAdmitted fields r.certificate.evidenceGraph), decide (SSAPassAdmitted fields r.evidenceGraph)]

/-- The record limits, the receipt's own fields and admission are the conjuncts of `outcome`. -/
theorem outcome_all (env : Replay.Environment) (executable : Digest .executable) (fields : SSAFields)
    (r : Receipt) :
    (Records.within (Records.receiptFile.encode r) &&
      (decide (Replay.ReceiptFieldChecks env executable r .lcb) && decide (Replay.Admits fields r))) =
      (outcome env executable fields r).all id := by
  simp only [outcome, List.all_cons, List.all_nil, id, Bool.and_true]
  rw [Bool.eq_iff_iff]
  simp only [Bool.and_eq_true, decide_eq_true_eq]
  simp only [Replay.ReceiptFieldChecks, Replay.Admits, and_assoc]

/-- **What the checked term decides of a receipt regraphing the produced one**: the conjuncts of
`outcome` at the run's fields (`Produce.lcbReceipt_check_fields`). -/
theorem replay_regraphed {r : Receipt} (regraphs : Replay.Regraphs receipt r) :
    replay r = (outcome env native.executable fields r).all id := by
  obtain ⟨F, -, graph, -, decided⟩ := Produce.lcbReceipt_check_fields receipt_eq
  have same : fields = F := by unfold fields; rw [graph, graphFields_ssaGraph]
  rw [same, ← outcome_all]
  exact decided regraphs

/-- The producer's receipt (`Produce.receipt`: the digest of the certificate's canonical encoding,
the verifier's executable digest, the environment's commands and trust list, the driver-attested
receipt graph after the certificate's nodes and the facts in the stated order) of the produced
certificate with the evidence graph `graph`. -/
def regraph (graph : List EvidenceNode) : Option Receipt :=
  Produce.receipt env native.executable { receipt.certificate with evidenceGraph := graph }

/-- A receipt `regraph` records regraphs the produced receipt. -/
theorem regraph_regraphs {graph : List EvidenceNode} {r : Receipt} (recorded : regraph graph = some r) :
    Replay.Regraphs receipt r :=
  Produce.receipt_regraphs recorded

/-- A receipt with the certificate and certificate digest of one that regraphs the produced receipt
regraphs it too. -/
theorem Regraphs.keep {r r' : Receipt} (regraphs : Replay.Regraphs receipt r)
    (cert : r'.certificate = r.certificate) (digest : r'.certificateDigest = r.certificateDigest) :
    Replay.Regraphs receipt r' := by
  obtain ⟨same, hashed⟩ := regraphs
  refine ⟨?_, ?_⟩
  · rw [cert]; exact same
  · rw [cert, digest]; exact hashed

/-- What the checked term decides of a derived receipt, read off its kernel-evaluated `outcome`. -/
theorem replay_of_outcome {derived : Option Receipt}
    (regraphs : ∀ r, derived = some r → Replay.Regraphs receipt r) {outcomes : List Bool}
    (evaluated : derived.map (outcome env native.executable fields) = some outcomes) :
    derived.map replay = some (outcomes.all id) := by
  cases recorded : derived with
  | none => rw [recorded] at evaluated; cases evaluated
  | some r =>
    rw [recorded, Option.map_some, Option.some.injEq] at evaluated
    rw [Option.map_some, replay_regraphed (regraphs r recorded), evaluated]

/-- A node whose SSA-pass payload leaves one more unit of work; every other node unchanged. -/
def bumpLeft (node : EvidenceNode) : EvidenceNode :=
  match node.evidence with
  | .ssaPass p => { node with evidence := .ssaPass { p with left := p.left + 1 } }
  | _ => node

end ConcreteChecks.Evidence.SSAPass
