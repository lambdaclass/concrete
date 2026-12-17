import Concrete.Premises.Statements
import Concrete.Slice0EndToEnd
import Concrete.Driver.BytesRefines

/-!
# Control: a root with a weakened statement (scripts/proofs/final_roots.lean)

The source-to-LCB root states `True ∨ Concrete.Premises.Slice0SourceToLCB`, which its reference
statement implies and which holds without any compiler proof. Its proof is the producer's proof of
the reference statement (`Concrete.Slice0EndToEnd.registered_refines`), injected, so its stream
carries the honest root's whole closure and its proofs check (`final_roots.lean` checks that
`leanchecker --from-export` replays it). The other roots are the real ones. Only a
statement comparison can refuse it.
-/

theorem Concrete.FinalRoots.slice0_source_to_lcb : True ∨ Concrete.Premises.Slice0SourceToLCB :=
  .inr Concrete.Slice0EndToEnd.registered_refines

theorem Concrete.FinalRoots.slice0_source_to_lcb_image : Concrete.Premises.Slice0LCBImage :=
  Concrete.Slice0EndToEnd.registered_lcb_image

theorem Concrete.FinalRoots.slice0_source_to_llvm : Concrete.Premises.Slice0SourceToLLVM :=
  Concrete.Slice0EndToEnd.registered_refines_llvm

theorem Concrete.FinalRoots.slice0_source_to_llvm_image : Concrete.Premises.Slice0LLVMImage :=
  Concrete.Slice0EndToEnd.registered_llvm_image

theorem Concrete.FinalRoots.slice0_source_to_lcb_bytes : Concrete.Premises.Slice0BytesToLCB :=
  Concrete.Driver.bytes_refines
