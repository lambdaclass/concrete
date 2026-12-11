import Concrete.NativeImage.Arm64Svc
import Concrete.Native.Entry

/-!
# The entry object's words under the vendored decoder (R-0754, round 6)

The entry object (`Concrete.NativeEntry`) writes every word but `bl main` as a fixed `.inst`.
`fixedWords_decode` decodes the fixed words of the stub list `NativeEntry.aarch64Linux` (the list
`NativeEntry.render` prints) with the vendored DeepMind decoder, the decoder of the machine the
checker runs (`Arm64Svc.Step`), by kernel evaluation, so a change to a fixed word of that list
that changes its decode fails the build here. The theorem reads the Lean list, not the rendered
text or the assembled object. The `x8` constants of the stubs equal the model's aarch64 `write` and
`exit_group` numbers (`numbers`).

`bl main` is not here: the linker fills its offset. The whole-image fixture runs
(`ConcreteChecks.NativeImage.RunControls`) execute the linked instructions of the committed images
from their parsed entry; checking the call target in an arbitrary linked image remains a checker
obligation.
-/

namespace Concrete.NativeImage.EntryWords

open Arm64
open Concrete.NativeEntry

/-- The stubs' `x8` constants are the model's aarch64 system-call numbers (`Syscall.decode`). -/
theorem numbers : nrWrite = Syscall.nrWrite .aarch64 ∧ nrExitGroup = Syscall.nrExitGroup .aarch64 :=
  ⟨rfl, rfl⟩

/-- A fixed word as the vendored decoder reads it. -/
def decodeWord (w : Nat) : Option Instr := Arm64.decode (BitVec.ofNat 32 w)

/-- `movz x8, #n`, as the vendored decoder returns it. -/
def movzX8Instr (n : BitVec 16) : Instr := .moveWide .W64 .MOVZ (.gpr 8#5) n 0

/-- **The fixed words of the aarch64-linux stubs, in object order**: `_start`'s
`movz x8, #94; svc #0; udf #0`, `write`'s `movz x8, #64; svc #0; ret`, `_exit`'s
`movz x8, #94; svc #0; udf #0` and `abort`'s `udf #0`. `udf #0` decodes to nothing; the machine
takes it, as every UDF word, to `SIGILL` (`Arm64Svc.Step.undefined`). -/
theorem fixedWords_decode :
    (fixedWords aarch64Linux).map decodeWord =
      [some (movzX8Instr 94#16), some Arm64Svc.svc0, none,
       some (movzX8Instr 64#16), some Arm64Svc.svc0, some (.ret (.gpr 30#5)),
       some (movzX8Instr 94#16), some Arm64Svc.svc0, none,
       none] := by
  decide +kernel

end Concrete.NativeImage.EntryWords
