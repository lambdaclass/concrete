import ConcreteChecks.Evidence.ReplayLLVM.Fixtures

/-!
# Kernel replay controls: LLVM receipts (R-0743 step 7d.4)

The kernel evaluates the LLVM producer (`Produce.llvmReceipt`) on the answer program
(`fn main() -> u8 { return 20 + 22; }`) in single-file mode, for the CLI's registered checked LLVM
claim on `x86_64-linux`: the run through the sparse parse and the two modules as written
(`LLVMInput.bytesAt`), each hashed by the list-form SHA-256. The replay environment and the native
digests are 32-byte fixtures, as in `ConcreteChecks.Evidence.Replay`
(`ConcreteChecks.Evidence.ReplayLLVM.Fixtures`). The positive control is
`Produce.llvmReceipt_check`, which covers every input, on that receipt.

Each negative control changes one input or one field of the produced receipt and is refused by the
structural lemmas of `Replay.checkLLVM` (`Replay.checkLLVM_refused`, `Replay.checkLLVM_unselected`,
`Replay.LLVMChecks.iff_fields`) on the producer's specification (`Produce.llvmReceipt_spec`); the
kernel evaluates only small facts (a failed claim selection, the record limits, the graph checks).
This module holds the positive control and the route and target controls; the record controls (a
forged graph, and the note controls: the expected note's digest, accepted, and the other backend's
expected note's digest, refused unless SHA-256 collides) are
`ConcreteChecks.Evidence.ReplayLLVM.Records`.
-/

namespace ConcreteChecks.Evidence.ReplayLLVM

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

set_option maxRecDepth 100000

/-- **Positive LLVM replay.** The checked term accepts the produced receipt's file
(`Produce.llvmReceipt_check` on the receipt the kernel produces, `produced`): decoding, selection, the
run, the kernel's rendering of both modules and every digest. -/
example : replay (build .checked) receipt = true := by
  have accepted := Produce.llvmReceipt_check receipt_eq
  exact accepted

/-- The registration selects no claim of the checked LLVM key at the unchecked key. -/
private theorem checked_unselected :
    (Driver.selectClaim registry (key .unchecked) ⟨Premises.RegistryLLVMProfile profile, rfl⟩ claim matches
      .error _) = true := by
  decide +kernel

-- The checked receipt's file, replayed for the unchecked route, is refused at claim selection
-- (`Produce.llvmReceipt_certificate`); every other input is the positive control's.
example : replay (build .unchecked) receipt = false := by
  obtain ⟨claimed, profiled⟩ := Produce.llvmReceipt_certificate receipt_eq
  exact Replay.checkLLVM_unselected profiled claimed checked_unselected

-- The receipt replayed for an `aarch64-macos` build is refused: the target is the verifier's input,
-- and `Replay.LLVMChecks` compares the recorded target (`x86_64-linux`,
-- `Produce.llvmReceipt_certificate`) with it, the one check that reads the verifier's target. Every
-- other input is the positive control's.
example : replay (build .checked .aarch64Macos) receipt = false := by
  have target := (Produce.llvmReceipt_certificate receipt_eq).2
  exact Replay.checkLLVM_refused fun _ _ checks => nomatch target ▸ checks.2.2.2.2.2.2.1

end ConcreteChecks.Evidence.ReplayLLVM
