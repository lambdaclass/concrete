import ConcreteChecks.Evidence.SSAPass.Fixtures

/-!
# SSA-pass replay controls (R-0743 step 7d.4, obligations 2, 3, 4 and 6 of "Obligations for 7d.4")

Each control starts from the producer's receipt of a Slice 1 build (`SSAPass.Fixtures`) and changes
it so that exactly one check of the checked term fails. Every derived receipt regraphs the produced
one (its certificate with another evidence graph and the digest of that certificate, recomputed by
the producer, or the produced certificate and digest unchanged), so what the checked term decides of
it is the conjunction `outcome` lists (`replay_regraphed`). Each control's kernel evaluation states
every conjunct, the failing one and the ones that hold.

* **The produced receipt** passes (`Produce.lcbReceipt_check`). Its certificate records one SSA-pass
  node and its facts project that node first: the stated order, the certificate's nodes before the
  receipt's (`receipt_shape`, `Certificate.factsFromEvidence`). Its `ssaPassCorrespondence` fact
  gives `SSAPassExact` between the endpoints of the Slice 1 bundle's run the registration selects
  (`receipt_correspondence`, through `Replay.check_ssaPassCorrespondence`, whose admitted payload's
  fields are the registered passes' endpoints, `Certificate.ssaFieldsOf_names`, related by
  `Driver.Slice1.ssaPasses_exact`).
* **A payload field** (`left`, the work the passes leave, one more) in the certificate's graph fails
  admission in the certificate's graph alone.
* **The facts reordered** (reversed: the same facts in another order) fail the graph checks alone.

The controls that move the node into the receipt's graph are in `ConcreteChecks.Evidence.SSAPass.Moved`,
the control at another slice's run in `ConcreteChecks.Evidence.SSAPass.OtherSlice`, and the control
at another bundle's run, whose endpoints are not the registered passes', in
`ConcreteChecks.Evidence.SSAPass.OtherBundle`.
-/

namespace ConcreteChecks.Evidence.SSAPass

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

set_option maxRecDepth 100000

/-! ## The produced receipt -/

/-- The produced receipt passes the checked term. -/
theorem receipt_accepted : replay receipt = true := Produce.lcbReceipt_check receipt_eq

/-- The produced certificate records one node, the SSA passes', and the facts follow the stated
order: the certificate's SSA-pass node, then the receipt's final image. -/
theorem receipt_shape :
    receipt.certificate.evidenceGraph.map (·.obligation) = [.ssaPasses] ∧
      receipt.facts.map (·.judgment) = [.ssaPassCorrespondence, .imageCorrespondence] ∧
      receipt.facts = factsFromEvidence receipt.certificate.evidenceGraph ++
        factsFromEvidence receipt.evidenceGraph := by
  decide +kernel

/-- **The replayed SSA-pass correspondence fact** (obligation 3). The produced receipt has an
`ssaPassCorrespondence` fact; it is the projection of the certificate's SSA-pass node, whose payload
`q` names the SSA endpoints of the Slice 1 bundle's run of `move-chain` at the recorded profile, and
`Driver.Slice1.SSAPassExact` relates them (`Certificate.SSAPassFact`, `Certificate.SSAPassEndpoints`). -/
theorem receipt_correspondence :
    ∃ fact ∈ receipt.facts, fact.judgment = .ssaPassCorrespondence ∧
      ∃ c, Driver.carriers (Driver.Slice1.passes (Premises.RegistryLCBProfile receipt.certificate.profile))
          build.route (build.input.stageSourceFor ConcreteSpec.StageInterface.sliceOne) = .ok c ∧
        ∃ q, SSAPassFact (receipt.certificate.evidenceGraph ++ receipt.evidenceGraph) fact q ∧
          SSAPassEndpoints (Driver.Slice1.passes (Premises.RegistryLCBProfile receipt.certificate.profile)) c q := by
  obtain ⟨-, r, decoded, means⟩ :=
    Replay.check_ssaPassCorrespondence (i := ⟨build, Records.receiptFile.encode receipt⟩) receipt_accepted
  cases Produce.decode_receipt decoded
  have projected : FactJudgment.ssaPassCorrespondence ∈ receipt.facts.map (·.judgment) := by
    rw [receipt_shape.2.1]
    simp
  obtain ⟨fact, member, judgment⟩ := List.mem_map.mp projected
  exact ⟨fact, member, judgment, means fact member judgment⟩

/-! ## A payload field in the certificate's graph -/

/-- The producer's receipt of the produced certificate with its SSA-pass payload's `left` changed. -/
def forgedPayload : Option Receipt := regraph (receipt.certificate.evidenceGraph.map bumpLeft)

/-- Every conjunct holds but admission in the certificate's graph. -/
theorem forgedPayload_outcome :
    forgedPayload.map (outcome env native.executable fields) =
      some [true, true, true, true, true, true, true, false, true] := by
  decide +kernel

/-- **The checked term refuses it**, by admission in the certificate's graph alone. -/
example : forgedPayload.map replay = some false :=
  (replay_of_outcome (fun _ => regraph_regraphs) forgedPayload_outcome).trans rfl

/-! ## The fact order (obligation 4) -/

/-- The produced receipt with its facts in the reverse order. -/
def reordered : Receipt := { receipt with facts := receipt.facts.reverse }

/-- The same facts, in another order: every conjunct holds but the graph checks. -/
theorem reordered_outcome :
    reordered.facts.Perm receipt.facts ∧ reordered.facts ≠ receipt.facts ∧
      outcome env native.executable fields reordered = [true, true, true, true, true, false, true, true, true] :=
  ⟨List.reverse_perm _, by decide +kernel, by decide +kernel⟩

/-- **The checked term refuses it**, by the graph checks alone. -/
example : replay reordered = false := by
  rw [replay_regraphed (r := reordered) (Replay.Regraphs.of_same receipt_hashed rfl rfl), reordered_outcome.2.2]
  rfl

end ConcreteChecks.Evidence.SSAPass
