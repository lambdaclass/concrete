import Concrete.Premises.Statements
import Concrete.Slice0EndToEnd
import Concrete.Driver.BytesRefines

/-!
# Control: a root proved from a nonstandard axiom (scripts/proofs/final_roots.lean)

The source-to-LCB root, with its reference statement, proved from an axiom asserting that statement.
The proof type-checks, so a kernel that does not police axioms accepts it. The other
roots are the real ones. Only an axiom policy (the standard three: propext, Classical.choice,
Quot.sound) can refuse it. `final_roots.lean` exports this module, as every stream, with the producer's proofs of the
roots as targets, so the stream carries the honest roots' closure, and checks that
`leanchecker --from-export` replays it.
-/

axiom Concrete.FinalRootsControl.assumed : Concrete.Premises.Slice0SourceToLCB

theorem Concrete.FinalRoots.slice0_source_to_lcb : Concrete.Premises.Slice0SourceToLCB :=
  Concrete.FinalRootsControl.assumed

theorem Concrete.FinalRoots.slice0_source_to_lcb_image : Concrete.Premises.Slice0LCBImage :=
  Concrete.Slice0EndToEnd.registered_lcb_image

theorem Concrete.FinalRoots.slice0_source_to_llvm : Concrete.Premises.Slice0SourceToLLVM :=
  Concrete.Slice0EndToEnd.registered_refines_llvm

theorem Concrete.FinalRoots.slice0_source_to_llvm_image : Concrete.Premises.Slice0LLVMImage :=
  Concrete.Slice0EndToEnd.registered_llvm_image

theorem Concrete.FinalRoots.slice0_source_to_lcb_bytes : Concrete.Premises.Slice0BytesToLCB :=
  Concrete.Driver.bytes_refines
