import ConcreteChecks.Certificate.Receipt
import ConcreteChecks.Certificate.Carriers
import ConcreteChecks.Certificate.CarriersSubstitution
import ConcreteChecks.Certificate.Selection
import ConcreteChecks.Certificate.Profiles
import ConcreteChecks.Certificate.ProfileCarriers
import ConcreteChecks.Certificate.Manifest
import ConcreteChecks.Certificate.ManifestBudgets
import ConcreteChecks.Certificate.ManifestPolicy
import ConcreteChecks.Certificate.ManifestRefusals
import ConcreteChecks.Certificate.ManifestDecode
import ConcreteChecks.Certificate.ManifestReplay
import ConcreteChecks.Certificate.Note

/-!
# Certificate controls

The controls of `Concrete.Certificate`, which the production module no longer elaborates. They
are split by topic and cost, each module importing only the modules whose helpers it uses:

- `Receipt`: fact derivation and revocation, image dependencies, the content-sensitive test codec
  and claim registration the other modules share, tool pins and handoffs, executable notes, the
  receipt evidence graph, and the receipt envelope controls;
- `Carriers`: helpers of the carrier-substitution controls (imports `Receipt`);
- `CarriersSubstitution`: the registered LCB run pairs, evaluated in the kernel, and substitution
  between registered carriers (imports `Carriers`);
- `Selection`: LLVM pre-link checks, shared claim and codec selection, and refusal certificates
  (imports `Receipt`);
- `Profiles`: stage and profile binding of refusal certificates (imports `Selection`);
- `ProfileCarriers`: profile binding of LLVM pre-link certificates (imports `Profiles`, and
  `CarriersSubstitution` so that the two modules' kernel evaluations never build at once);
- `Manifest`: the manifest helpers, the raised SSA work limit and the header form of
  `[policy] max-stack-bytes`;
- `ManifestBudgets`, `ManifestPolicy`: manifests `ProjectMatches` accepts at the default limits
  and through `[policy]` (import `Manifest`);
- `ManifestRefusals`: manifests `manifestSelection` refuses (imports `Manifest`);
- `ManifestDecode`: `decodeManifest` refusals and their source ranges;
- `ManifestReplay`: the recorded manifest identity, language-rules version, SSA work limit and
  image stack budget replayed on the LLVM and LCB pre-link, receipt and refusal paths (imports
  `ProfileCarriers` and `Manifest`);
- `Note`: driver-attested replay with and without a non-loaded note (imports `Receipt`).

`scripts/proofs/trust_ban.sh` covers these modules as it covers every source under
`ConcreteChecks/`: no constant they declare depends on `sorryAx`, a native-evaluation axiom or
`Lean.trustCompiler`, and none is an axiom (E, D); each `example` that Lean accepts depends only on
`propext`, `Quot.sound` and `Classical.choice` (X); and no source spells a banned trust word (S).
-/
