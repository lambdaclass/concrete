import ConcreteChecks.Certificate.Fixtures
import ConcreteChecks.Certificate.Receipt
import ConcreteChecks.Certificate.Substitution
import ConcreteChecks.Certificate.LLVM
import ConcreteChecks.Certificate.Refusal
import ConcreteChecks.Certificate.Manifest
import ConcreteChecks.Certificate.ManifestBudgets
import ConcreteChecks.Certificate.ManifestPolicy
import ConcreteChecks.Certificate.ManifestRefusals
import ConcreteChecks.Certificate.ManifestDecode

/-!
# Certificate controls

The controls of the evidence checks of `Concrete.Certificate`, which the production module does not
elaborate. They are split by topic and cost, each module importing only the modules whose helpers
it uses:

- `Fixtures`: the test builds, the producer's records of them (`Concrete.Evidence.Produce`) with
  the lemmas that read each record's fields off the producer's specification, and the manifest
  helpers (`pinned`, `recorded`, `projectMatches_of`) the other modules share;
- `Receipt`: evidence graphs, LCB receipts (envelope, note, project binding, profile and the
  `[policy] max-stack-bytes` budget) and driver-attested replay (imports `Fixtures`);
- `Substitution`: substitution between registered carriers (imports `Fixtures`);
- `LLVM`: LLVM pre-link certificates, their project binding and the policy budget (imports
  `Fixtures`);
- `Refusal`: refusal certificates, their stage, profile and project binding and the policy budget
  (imports `Fixtures`);
- `Manifest`: the raised SSA work limit and the header form of `[policy] max-stack-bytes`
  (imports `Fixtures`);
- `ManifestBudgets`, `ManifestPolicy`: manifests `ProjectMatches` accepts at the default limits
  and through `[policy]` (import `Manifest`);
- `ManifestRefusals`: manifests `manifestSelection` refuses (imports `Manifest`);
- `ManifestDecode`: `decodeManifest` refusals and their source ranges.

`scripts/proofs/trust_ban.sh` covers these modules as it covers every source under
`ConcreteChecks/`: no constant they declare depends on `sorryAx`, a native-evaluation axiom or
`Lean.trustCompiler`, and none is an axiom (E, D); each `example` that Lean accepts depends only on
`propext`, `Quot.sound` and `Classical.choice` (X); and no source spells a banned trust word (S).
-/
