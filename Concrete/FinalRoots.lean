import Concrete.Premises.Statements
import Concrete.Slice0EndToEnd
import Concrete.Driver.BytesRefines

/-!
# Slice 0's final theorem roots

The theorems the external checkers re-check for slice 0's published claims
([before-slice-1 agreement](../docs/decisions.md#decided-2026-12-06-before-slice1), item 4;
ROADMAP R-0762). One root per published statement: for each composed theorem of
`Concrete.Premises.composed` (Concrete/PremiseCatalog.lean), its proposition and the proposition of
the image step after it, and Slice 0's published end theorem (`Concrete.Premises.endTheorem`, the
root over the bytes `concrete build` reads, R-0760) at the byte statement of the registered chain
it is the byte root of (`Concrete.Premises.endChain`), named after the composed theorem it restates
(`<id>_bytes`). The LLVM byte restatement (`Concrete.Driver.bytes_refines_llvm`) is the byte root of
the LLVM chains, not the published end theorem, so it has no root here. Each root states its
proposition exactly (the proposition constant, not its unfolding) and is proved by the theorem the catalog or the chain names for it (up to the
eta-expansion over the statement's implicit binders that elaboration introduces), so a root adds no
proof of its own.

The roots are separate constants so that `lake comparator` can judge them against a reference
module (`scripts/proofs/final_roots/Reference.lean`) that restates them by name: the reference
imports the modules defining each proposition, and those also declare the catalog theorems.
`scripts/proofs/final_roots.lean` checks that this namespace holds exactly one root per catalog
statement, each of the stated type and value, and runs the eight checkers on them.
-/

namespace Concrete.FinalRoots

/-- `slice0_source_to_lcb`: the catalog's composed source-to-LCB statement. -/
theorem slice0_source_to_lcb : Concrete.Premises.Slice0SourceToLCB :=
  Concrete.Slice0EndToEnd.registered_refines

/-- `slice0_source_to_lcb`'s image step: the registered LCB output to its native image, under the
named LCB-path premises the statement carries. -/
theorem slice0_source_to_lcb_image : Concrete.Premises.Slice0LCBImage :=
  Concrete.Slice0EndToEnd.registered_lcb_image

/-- `slice0_source_to_lcb`'s end theorem: the composed statement restated from the bytes one
`concrete build` reads (`Concrete.Driver.bytes_refines`). -/
theorem slice0_source_to_lcb_bytes : Concrete.Premises.Slice0BytesToLCB :=
  Concrete.Driver.bytes_refines

/-- `slice0_source_to_llvm`: the catalog's composed source-to-LLVM statement, under the printer
premise the statement carries. -/
theorem slice0_source_to_llvm : Concrete.Premises.Slice0SourceToLLVM :=
  Concrete.Slice0EndToEnd.registered_refines_llvm

/-- `slice0_source_to_llvm`'s image step: the source program to the native image of the registered
module pair, under the printer premise and the named LLVM-path premises the statement carries. -/
theorem slice0_source_to_llvm_image : Concrete.Premises.Slice0LLVMImage :=
  Concrete.Slice0EndToEnd.registered_llvm_image

end Concrete.FinalRoots
