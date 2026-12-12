import Concrete.Premises.Statements
import Concrete.Slice0EndToEnd

/-!
# Slice 0's final theorem roots

The theorems the external checkers re-check for slice 0's published claims
([before-slice-1 agreement](../docs/decisions.md#decided-2026-12-06-before-slice1), item 4;
ROADMAP R-0762). One root per published statement of `Concrete.Premises.composed` (Concrete/PremiseCatalog.lean): for each
composed theorem, its proposition, and the proposition of the image step after it. Each root
states its catalog proposition exactly (the proposition constant, not its unfolding) and is proved
by the theorem the catalog names for it (up to the eta-expansion over the statement's implicit
binders that elaboration introduces), so a root adds no proof of its own.

The roots are separate constants so that `lake comparator` can judge them against a reference
module (`scripts/proofs/final_roots/Reference.lean`) that restates them by name: the reference
imports the modules defining each proposition, and those also declare the catalog theorems.
`scripts/proofs/final_roots.lean` checks that this namespace holds exactly one root per catalog
statement, each of the stated type and value, and runs the five checkers on them.
-/

namespace Concrete.FinalRoots

/-- `slice0_source_to_lcb`: the catalog's composed source-to-LCB statement. -/
theorem slice0_source_to_lcb : Concrete.Premises.Slice0SourceToLCB :=
  Concrete.Slice0EndToEnd.registered_refines

/-- `slice0_source_to_lcb`'s image step: the registered LCB output to its native image, under the
named LCB-path premises the statement carries. -/
theorem slice0_source_to_lcb_image : Concrete.Premises.Slice0LCBImage :=
  Concrete.Slice0EndToEnd.registered_lcb_image

end Concrete.FinalRoots
