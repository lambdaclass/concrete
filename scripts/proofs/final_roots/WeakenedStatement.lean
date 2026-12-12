import Concrete.Premises.Statements
import Concrete.Slice0EndToEnd

/-!
# Control: a root with a weakened statement (scripts/proofs/final_roots.lean)

The source-to-LCB root states `True ∨ Concrete.Premises.Slice0SourceToLCB`, which its reference
statement implies and which holds without any compiler proof; it is proved honestly, so every
kernel accepts it. The image root is the real one. Only a statement comparison can refuse it.
-/

theorem Concrete.FinalRoots.slice0_source_to_lcb : True ∨ Concrete.Premises.Slice0SourceToLCB :=
  .inl trivial

theorem Concrete.FinalRoots.slice0_source_to_lcb_image : Concrete.Premises.Slice0LCBImage :=
  Concrete.Slice0EndToEnd.registered_lcb_image
