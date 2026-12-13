import Concrete.Evidence.Replay
import Concrete.Native.Handoff
import Concrete.Slice0EndToEnd

/-!
# The registered theorems of each receipt kind

The theorems whose statements give each kind of receipt (`Concrete.Premises.ReceiptKind`) its
guarantee. A premise's status on a kind is derived from them
(`scripts/checks/compiler/premise_catalog.lean`): discharged by the first of them that concludes one
of the Lean propositions that state the premise (`Premise.propositions`) without taking one;
otherwise open if one of those propositions occurs in the hypotheses of one of these statements, or
if no Lean proposition states the premise; otherwise not needed. The list is assembled from the
registries that already name these theorems (`Driver.chains`, `Premises.composed`,
`Native.tracedLinks`), and names here the ones no registry named before (the replay soundness
theorems and the image-validated receipt's theorems); none comes from the premise catalog:

* a driver-attested receipt (the image bound by the build's handoff, what `concrete build`
  writes): the soundness of the three replay checks (`Evidence.Replay.sound`, `soundLLVM`,
  `soundRefusal`), the chain roots, driver theorems and byte roots of `Driver.chains`, the
  composed theorem and its image step (`Premises.composed`), and the traced links of both
  backends (`Native.tracedLinks`);
* an image-validated receipt: the image step it concludes
  (`Certificate.ValidatedReceiptChecks.sourceImageObservations`), and for a proved-stack claim the
  stack adequacy its replay establishes (`Certificate.ImageClaim.checkedStackAdequate`).
-/

namespace Concrete.Premises

/-- The registered theorems of a receipt kind, in registry order. -/
def ReceiptKind.theorems : ReceiptKind → List Lean.Name
  | .driverAttested =>
    [``Evidence.Replay.sound, ``Evidence.Replay.soundLLVM, ``Evidence.Replay.soundRefusal] ++
      Driver.chains.flatMap (fun c => [c.root, c.driver.1] ++ (c.bytes.map (·.1)).toList) ++
      composed.flatMap (fun c => [c.theoremName, c.imageTheorem]) ++
      Native.tracedLinks .lcb ++ Native.tracedLinks .llvm
  | .conditionalStack => [``Certificate.ValidatedReceiptChecks.sourceImageObservations]
  | .provedStack =>
    [``Certificate.ValidatedReceiptChecks.sourceImageObservations, ``Certificate.ImageClaim.checkedStackAdequate]

end Concrete.Premises
