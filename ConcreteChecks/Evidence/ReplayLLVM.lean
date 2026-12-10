import ConcreteChecks.Evidence.ReplayLLVM.Fixtures

/-!
# Kernel replay controls: LLVM receipts (R-0743 step 7d.4)

The kernel evaluates the LLVM producer (`Produce.llvmReceipt`) and the checked term
`Replay.checkLLVM` on the answer program (`fn main() -> u8 { return 20 + 22; }`) in single-file
mode, for the CLI's registered checked LLVM claim on `x86_64-linux`: the run through the sparse
parse and the two modules as written (`LLVMInput.bytesAt`), each hashed by the list-form SHA-256.
The replay environment and the native digests are 32-byte fixtures, as in
`ConcreteChecks.Evidence.Replay` (`ConcreteChecks.Evidence.ReplayLLVM.Fixtures`).
`Produce.llvmReceipt_check` covers every input.

Each negative control changes one input or one field of the produced receipt and is refused by
the kernel's evaluation of `Replay.checkLLVM`. This module holds the positive control and the route
and target controls; the record controls (a forged graph, and the note controls, which record the
expected note's digest, accepted, and another digest, refused) are
`ConcreteChecks.Evidence.ReplayLLVM.Records`.
-/

namespace ConcreteChecks.Evidence.ReplayLLVM

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

set_option maxRecDepth 100000

/-- **Positive LLVM replay, evaluated by the kernel.** The checked term accepts the produced
receipt's file: decoding, selection, the run, the kernel's rendering of both modules and every
digest. -/
example : replay (build .checked) receipt = true := by decide +kernel

-- The checked receipt's file, replayed for the unchecked route, is refused at claim selection;
-- every other input is the positive control's.
example : replay (build .unchecked) receipt = false := by decide +kernel

-- The receipt replayed for an `aarch64-macos` build is refused: the target is the verifier's input,
-- and `Replay.LLVMChecks` compares the recorded target with it, the one check that reads the
-- verifier's target. Every other input is the positive control's.
example : replay (build .checked .aarch64Macos) receipt = false := by decide +kernel

end ConcreteChecks.Evidence.ReplayLLVM
