/-!
# Decoded instructions for the opcode census (R-0754)

What the census decoders report for one instruction: its address, length and encoding form, whether
the decoder's tables know it, its control flow, the code addresses it computes, and what it does to
the register that carries a Linux system-call number. Census tooling: nothing here is trusted by a
theorem, and the checker's ISA model will not be derived from it.
-/

namespace Concrete.NativeImage.Census

/-- Where control goes after an instruction. Addresses are 64-bit. -/
inductive Flow where
  /-- To the next instruction only. -/
  | next
  /-- To `target` only (direct unconditional jump). -/
  | jump (target : Nat)
  /-- To `target` or the next instruction (direct conditional branch). -/
  | branch (target : Nat)
  /-- To `target`, which returns to the next instruction (direct call). -/
  | call (target : Nat)
  /-- To a computed address (indirect jump). -/
  | indirectJump
  /-- To a computed address that returns to the next instruction (indirect call). -/
  | indirectCall
  /-- Return. -/
  | ret
  /-- A system call; execution continues at the next instruction. -/
  | syscall
  /-- No successor: a trap, a halt, or bytes the tables do not know. -/
  | stop
  deriving DecidableEq, Repr, Inhabited

/-- What an instruction does to the system-call number register (`rax` on x86-64, `x8` on
AArch64). -/
inductive NumberEffect where
  /-- Leaves it unchanged. -/
  | keeps
  /-- Sets it to a constant. -/
  | sets (value : Nat)
  /-- May change it in another way (conservative: any instruction naming the register, any call). -/
  | clobbers
  deriving DecidableEq, Repr, Inhabited

/-- One decoded instruction. -/
structure Insn where
  address : Nat
  length : Nat
  /-- The encoding form: opcode and selecting fields, operands dropped. -/
  form : String
  /-- The decoder's tables name the encoding (false for the words they do not decode; some
  unallocated encodings are still named, as each decoder's module header states). -/
  known : Bool
  flow : Flow
  /-- Addresses the instruction computes from its encoding (PC-relative operands, absolute
  immediates) and, for an AArch64 `add` after `adrp`, from the page an earlier `adrp` loaded:
  candidate code addresses reached through registers or memory. -/
  constants : List Nat
  number : NumberEffect
  deriving Repr, Inhabited

def Insn.next (i : Insn) : Nat := i.address + i.length

/-- `v`, an `n`-byte two's-complement value, as an integer. -/
def signed (v n : Nat) : Int :=
  if v < 2 ^ (8 * n - 1) then v else (v : Int) - 2 ^ (8 * n)

/-- `base + offset` in 64-bit arithmetic (`Int` `%` is the nonnegative remainder). -/
def addSigned (base : Nat) (offset : Int) : Nat :=
  (((base : Int) + offset) % (2 ^ 64 : Int)).toNat

end Concrete.NativeImage.Census
