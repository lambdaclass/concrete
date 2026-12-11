import ConcreteChecks.Evidence.SSAPass.Fixtures

/-!
# SSA-pass replay controls: the node in the receipt's graph (R-0743 step 7d.4, obligations 2, 4, 6)

Admission is one rule in both graphs. These controls start from the producer's Slice 1 receipt
(`ConcreteChecks.Evidence.SSAPass.Fixtures`), record through the producer its certificate with no
node of its own, and move the certificate's SSA-pass node into the receipt's graph, numbered after
its nodes, with the facts recomputed in the stated order (`moveIn`: `factsFromEvidence` of the
certificate's graph followed by the receipt's). Unchanged, the node is admitted there and replay
accepts the receipt; with its payload's `left` one more, it fails admission in the receipt's graph
alone. What the checked term decides of each is the conjunction `outcome` lists
(`replay_regraphed`).
-/

namespace ConcreteChecks.Evidence.SSAPass

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

set_option maxRecDepth 100000

/-! ## The node moved into the receipt's graph (obligations 2 and 4) -/

/-- `r` with `node` appended to its graph, numbered after the certificate's nodes and its own, and
its facts recomputed in the stated order (`factsFromEvidence` of the certificate's graph followed by
the receipt's). -/
def moveIn (node : EvidenceNode) (r : Receipt) : Receipt :=
  let graph := r.evidenceGraph ++ [{ node with id := r.certificate.evidenceGraph.length + r.evidenceGraph.length }]
  { r with evidenceGraph := graph, facts := factsFromEvidence (r.certificate.evidenceGraph ++ graph) }

/-- The producer's receipt of the produced certificate with no node of its own, with the produced
certificate's node, changed by `change`, moved into the receipt's graph. -/
def moved (change : EvidenceNode → EvidenceNode) : Option Receipt :=
  (regraph []).bind fun r => receipt.certificate.evidenceGraph.head?.map fun node => moveIn (change node) r

theorem moved_regraphs {change : EvidenceNode → EvidenceNode} {r : Receipt} (recorded : moved change = some r) :
    Replay.Regraphs receipt r := by
  obtain ⟨base, based, moving⟩ := Option.bind_eq_some_iff.mp recorded
  obtain ⟨node, -, rfl⟩ := Option.map_eq_some_iff.mp moving
  exact Regraphs.keep (regraph_regraphs based) rfl rfl

/-- The moved node, unchanged: every conjunct holds. -/
theorem moved_outcome :
    (moved id).map (outcome env native.executable fields) =
      some [true, true, true, true, true, true, true, true, true] := by
  decide +kernel

/-- **Positive control: the checked term accepts the node in the receipt's graph.** -/
example : (moved id).map replay = some true :=
  (replay_of_outcome (fun _ => moved_regraphs) moved_outcome).trans rfl

/-- The moved node with its payload's `left` changed: every conjunct holds but admission in the
receipt's graph. -/
theorem movedPayload_outcome :
    (moved bumpLeft).map (outcome env native.executable fields) =
      some [true, true, true, true, true, true, true, true, false] := by
  decide +kernel

/-- **The checked term refuses it**, by admission in the receipt's graph alone. -/
example : (moved bumpLeft).map replay = some false :=
  (replay_of_outcome (fun _ => moved_regraphs) movedPayload_outcome).trans rfl

end ConcreteChecks.Evidence.SSAPass
