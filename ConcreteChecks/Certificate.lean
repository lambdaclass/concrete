import Lean.Elab.Command
import Lean.Util.CollectAxioms
import ConcreteChecks.Certificate.Receipt
import ConcreteChecks.Certificate.Carriers
import ConcreteChecks.Certificate.CarriersChecked
import ConcreteChecks.Certificate.CarriersUnchecked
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
- `CarriersChecked`, `CarriersUnchecked`: the registered checked and unchecked LCB run pairs,
  each evaluated in the kernel, and the content substitutions between them (import `Carriers`);
- `CarriersSubstitution`: substitution between a checked and an unchecked registered carrier
  (imports both);
- `Selection`: LLVM pre-link checks, shared claim and codec selection, and refusal certificates
  (imports `Receipt`);
- `Profiles`: stage and profile binding of refusal certificates (imports `Selection`);
- `ProfileCarriers`: profile binding of LLVM pre-link certificates (imports `Profiles` and
  `Carriers`);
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

`ConcreteChecks` is outside the axiom inventory of `scripts/proofs/axioms.sh`, which covered these
controls while they were in `Concrete`. The command below keeps that check for them: every
constant the modules under `ConcreteChecks/Certificate/` declare (theorems, definitions and
generated helpers, private ones included) depends only on `propext`, `Quot.sound` and
`Classical.choice` (`Lean.collectAxioms`), and every `.lean` file under `ConcreteChecks/Certificate/` is imported here, so none escapes the
check. An `example` is discarded after the kernel checks it, so it is not among the constants this
command sees.
-/

open Lean Elab Command in
run_cmd do
  let env ← getEnv
  let standard := [``propext, ``Quot.sound, ``Classical.choice]
  let dir := (System.FilePath.mk (← getFileName)).withExtension ""
  let mut modules : Array Name := #[]
  for entry in ← dir.readDir do
    if let (some stem, some "lean") := (entry.path.fileStem, entry.path.extension) then
      modules := modules.push (.str `ConcreteChecks.Certificate stem)
  for module in modules do
    unless env.header.moduleNames.contains module do
      throwError m!"{module} is not imported here, so its constants are not checked"
  let mut checked : Nat := 0
  for (name, _) in env.constants.map₁ do
    let some index := env.getModuleIdxFor? name | continue
    let module := env.header.moduleNames[index.toNat]!
    unless modules.contains module do continue
    checked := checked + 1
    for ax in ← collectAxioms name do
      unless standard.contains ax do
        throwError m!"{name} ({module}) depends on the axiom {ax}"
  if modules.isEmpty || checked == 0 then
    throwError m!"found {modules.size} modules and {checked} constants under {dir}"
