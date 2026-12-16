import Concrete.Premises.Statements
import Concrete.Slice0EndToEnd
import Concrete.Driver.BytesRefines
import Lean.Elab.Command

/-!
# Control: a root handed another root's proof (scripts/proofs/final_roots.lean)

The source-to-LCB root, added to the environment WITHOUT kernel checking (`debug.skipKernelTC`), with
the producer's proof of the image root (`Concrete.Slice0EndToEnd.registered_lcb_image`) as its value.
The two statements are different propositions, neither definitionally equal to the other (their
first binders range over different inductive types), so every proof checker must refuse this
declaration. The other roots are the real ones. This is the `.olean` form of the control,
for the checkers that replay `.olean` files (`leanchecker --fresh`, `lean4lean --fresh`), which name
the declaration they refuse; the stream checkers get the honest stream with one root's proof swapped
instead (`export_inventory.py swap`), which differs from the accepted stream only there.
-/

set_option debug.skipKernelTC true in
run_cmd Lean.Elab.Command.liftCoreM <| Lean.addDecl <| .thmDecl {
  name := `Concrete.FinalRoots.slice0_source_to_lcb
  levelParams := []
  type := .const ``Concrete.Premises.Slice0SourceToLCB []
  value := .const ``Concrete.Slice0EndToEnd.registered_lcb_image [] }

theorem Concrete.FinalRoots.slice0_source_to_lcb_image : Concrete.Premises.Slice0LCBImage :=
  Concrete.Slice0EndToEnd.registered_lcb_image

theorem Concrete.FinalRoots.slice0_source_to_llvm : Concrete.Premises.Slice0SourceToLLVM :=
  Concrete.Slice0EndToEnd.registered_refines_llvm

theorem Concrete.FinalRoots.slice0_source_to_llvm_image : Concrete.Premises.Slice0LLVMImage :=
  Concrete.Slice0EndToEnd.registered_llvm_image

theorem Concrete.FinalRoots.slice0_source_to_lcb_bytes : Concrete.Premises.Slice0BytesToLCB :=
  Concrete.Driver.bytes_refines
