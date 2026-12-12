/-!
# The no-libc entry object (R-0754, round 6)

The owner's [2026-12-10 decision](../../docs/decisions.md#decided-2026-12-10-libc-target) gives
slice 0's checked Linux images no libc. This module is the Lean source of the one object that
replaces it on aarch64-linux (`docs/proposals/no-libc-entry.md`): four bare stubs that define the
symbols the sealed runtime (`Concrete/Backend/Runtime.lean`, both renderers) already calls, so the
runtime's bytes do not change.

| Symbol | Body | Called by |
| --- | --- | --- |
| `_start` | `bl main`; `exit_group(x0)`; `udf #0` | the kernel, as `e_entry` |
| `write` | `write(x0, x1, x2)`; `ret` | `concrete_rt_write_all` |
| `_exit` | `exit_group(x0)`; `udf #0` | the trap arms of `main` |
| `abort` | `udf #0` | the invalid-word arm of `main` |

Every word is a fixed A64 encoding written as `.inst`, so the assembler copies it and chooses
nothing, except `bl main`, whose offset the linker fills (`R_AARCH64_CALL26`). The words decode,
under the vendored DeepMind decoder, to the instructions named in the table
(`Concrete.NativeImage.EntryWords`, by kernel evaluation); a change to a listed word whose decode
then differs from the table fails those lemmas.

`render` is the assembly text. The policy pins its assembled object as a link input of the
freestanding platform (`NativePolicy.Platform.armLinuxFreestanding`, `entry`): `nix/RenderEntry.lean`
writes the text and assembles it with the pinned clang and the flags of `Policy.assemble`, and the
Nix package check re-assembles the text with the policy's own assembler job and requires the pinned
bytes. Nothing trusts the assembler or the linker: the checker reads the linked image.
-/

namespace Concrete.NativeEntry

/-- The Linux system-call numbers the stubs pass in `x8` on aarch64 (`include/uapi/asm-generic/unistd.h`;
`Concrete.NativeImage.Syscall.nrWrite`, `nrExitGroup`, tied by `EntryWords.numbers`). -/
def nrWrite : Nat := 64
def nrExitGroup : Nat := 94

/-- `movz x8, #imm` (`sf = 1`, `hw = 0`, `Rd = 8`), for `imm < 2^16`. -/
def movzX8 (imm : Nat) : Nat := 0xd2800008 + imm * 32
/-- `svc #0`. -/
def svc0 : Nat := 0xd4000001
/-- `ret` (`ret x30`). -/
def ret : Nat := 0xd65f03c0
/-- `udf #0`: permanently undefined; Linux delivers `SIGILL`. -/
def udf0 : Nat := 0x00000000

/-- One instruction of a stub: a fixed word, or the call to `main`, the object's only relocation. -/
inductive Insn where
  | word (w : Nat)
  | callMain
  deriving DecidableEq, Repr

/-- A global function symbol and its body. -/
structure Stub where
  name : String
  body : List Insn
  deriving DecidableEq, Repr

/-- The aarch64-linux stubs, in object order. -/
def aarch64Linux : List Stub :=
  [⟨"_start", [.callMain, .word (movzX8 nrExitGroup), .word svc0, .word udf0]⟩,
   ⟨"write", [.word (movzX8 nrWrite), .word svc0, .word ret]⟩,
   ⟨"_exit", [.word (movzX8 nrExitGroup), .word svc0, .word udf0]⟩,
   ⟨"abort", [.word udf0]⟩]

/-- The fixed words of the stubs, in order (every word but `bl main`). -/
def fixedWords (stubs : List Stub) : List Nat :=
  stubs.flatMap fun s => s.body.filterMap fun | .word w => some w | .callMain => none

private def hex8 (n : Nat) : String :=
  let d := Nat.toDigits 16 n
  "0x" ++ String.ofList (List.replicate (8 - d.length) '0' ++ d)

private def renderInsn : Insn → String
  | .word w => s!"\t.inst {hex8 w}\n"
  | .callMain => "\tbl main\n"

private def renderStub (s : Stub) : String :=
  s!"\t.globl {s.name}\n\t.type {s.name}, %function\n\t.p2align 2\n{s.name}:\n" ++
    String.join (s.body.map renderInsn) ++ s!"\t.size {s.name}, .-{s.name}\n"

/-- The assembly text of the entry object: one `.text` section holding the stubs, and an empty
`.note.GNU-stack` section, the GNU marking of an object that needs no executable stack. The pinned
`ld.lld` makes the stack non-executable with or without it, so the linked image does not change. -/
def render (stubs : List Stub) : String :=
  "\t.text\n" ++ String.join (stubs.map renderStub) ++ "\t.section .note.GNU-stack,\"\",%progbits\n"

/-- The stage and pinned file names of the entry object. -/
def sourceName : String := "entry.s"
def objectName : String := "entry.o"

end Concrete.NativeEntry
