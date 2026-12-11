import Concrete.NativeImage.Census.Insn

/-!
# x86-64 encoding forms for the opcode census (R-0754)

A length decoder for 64-bit mode that splits a byte string into instructions and names each one's
**encoding form**: the legacy prefixes, whether a `REX` prefix is present and its `W` bit, the
opcode map and opcode, the `ModRM.reg` digit for group opcodes (and also `ModRM.rm`, `mod = 3`
being implicit in the register form, for the group opcodes `wholeModRM` lists), the addressing form of a memory operand and the
immediate width. A `REX` prefix without `W` is part of the form because it changes the meaning of
byte-register operands (`sil`/`dil`/`spl`/`bpl` instead of `dh`/`bh`/`ah`/`ch`); `REX.B` is part of
the form of opcode `90`, where it turns `nop` into `xchg r8d, eax`. Register numbers,
displacements and immediate values are operands and are dropped, so the census counts forms, not
operand choices. Each instruction also reports its control flow, the addresses it computes from its
encoding, and its effect on `rax` (the system-call number register).

This is census tooling, not the checker's decoder: it fixes the ISA subset from data before a model
is written. Nothing here is trusted by a theorem, and the census check cross-checks its instruction
boundaries, its unknown encodings and its forms against `llvm-objdump`. Encodings outside the
tables (VEX, EVEX, XOP, 3DNow!, and the opcodes the one-byte and two-byte tables leave out) are
reported as `undecoded`, one byte at a time. The tables do not check every encoding: every
`0F 38` and `0F 3A` opcode is named, and so is a group opcode with an unallocated `ModRM.reg` digit
(such as `FF /7`); inside the executable sections the cross-check refuses a census that names a
word `llvm-objdump` prints as `(bad)` or `<unknown>`.
-/

namespace Concrete.NativeImage.Census.X86_64

/-- Immediate (or branch displacement) shape of an opcode. -/
inductive Imm where
  | none | b | w | z | v | wb | moffs | rel32 | testB | testZ
  deriving DecidableEq, Repr

/-- Opcode maps. -/
inductive Map where
  | one | twoByte | three38 | three3A
  deriving DecidableEq, Repr

def Map.render : Map → String
  | .one => "" | .twoByte => "0f " | .three38 => "0f38 " | .three3A => "0f3a "

def hex2 (n : Nat) : String :=
  let d := Nat.toDigits 16 n
  String.ofList (if d.length < 2 then '0' :: d else d)

/-- The census's one-byte opcode table: `some (hasModRM, imm)`, `none` for the opcodes it leaves
out (the invalid-in-64-bit-mode opcodes it lists, and those outside the census tables); it is not
shown to list every opcode invalid in 64-bit mode. Prefixes and `0F` are handled by the caller. -/
def oneByte (op : Nat) : Option (Bool × Imm) :=
  if op < 0x40 then
    if op ∈ [0x06, 0x07, 0x0e, 0x16, 0x17, 0x1e, 0x1f, 0x27, 0x2f, 0x37, 0x3f] then none
    else match op % 8 with
      | 0 | 1 | 2 | 3 => some (true, .none)
      | 4 => some (false, .b)
      | 5 => some (false, .z)
      | _ => none
  else if op < 0x60 then some (false, .none)
  else if op = 0x63 then some (true, .none)
  else if op = 0x68 then some (false, .z)
  else if op = 0x69 then some (true, .z)
  else if op = 0x6a then some (false, .b)
  else if op = 0x6b then some (true, .b)
  else if 0x6c ≤ op ∧ op < 0x70 then some (false, .none)
  else if 0x70 ≤ op ∧ op < 0x80 then some (false, .b)
  else if op = 0x80 ∨ op = 0x83 then some (true, .b)
  else if op = 0x81 then some (true, .z)
  else if 0x84 ≤ op ∧ op < 0x90 then some (true, .none)
  else if 0x90 ≤ op ∧ op < 0xa0 then (if op = 0x9a then none else some (false, .none))
  else if 0xa0 ≤ op ∧ op < 0xa4 then some (false, .moffs)
  else if op = 0xa8 then some (false, .b)
  else if op = 0xa9 then some (false, .z)
  else if 0xa4 ≤ op ∧ op < 0xb0 then some (false, .none)
  else if 0xb0 ≤ op ∧ op < 0xb8 then some (false, .b)
  else if 0xb8 ≤ op ∧ op < 0xc0 then some (false, .v)
  else if op = 0xc0 ∨ op = 0xc1 ∨ op = 0xc6 then some (true, .b)
  else if op = 0xc7 then some (true, .z)
  else if op = 0xc2 ∨ op = 0xca then some (false, .w)
  else if op = 0xc8 then some (false, .wb)
  else if op = 0xcd then some (false, .b)
  else if op ∈ [0xc3, 0xc9, 0xcb, 0xcc, 0xcf] then some (false, .none)
  else if 0xd0 ≤ op ∧ op < 0xd4 then some (true, .none)
  else if op = 0xd7 then some (false, .none)
  else if 0xd8 ≤ op ∧ op < 0xe0 then some (true, .none)
  else if 0xe0 ≤ op ∧ op < 0xe8 then some (false, .b)
  else if op = 0xe8 ∨ op = 0xe9 then some (false, .rel32)
  else if op = 0xeb then some (false, .b)
  else if 0xec ≤ op ∧ op < 0xf0 then some (false, .none)
  else if op ∈ [0xf1, 0xf4, 0xf5, 0xf8, 0xf9, 0xfa, 0xfb, 0xfc, 0xfd] then some (false, .none)
  else if op = 0xf6 then some (true, .testB)
  else if op = 0xf7 then some (true, .testZ)
  else if op = 0xfe ∨ op = 0xff then some (true, .none)
  else none

/-- Two-byte (`0F xx`) opcode table; `0F 38` and `0F 3A` are handled by the caller. -/
def twoByte (op : Nat) : Option (Bool × Imm) :=
  if op ∈ [0x04, 0x0a, 0x0c, 0x0f, 0x24, 0x25, 0x26, 0x27, 0x36, 0x39, 0x3b, 0x3c, 0x3d, 0x3e,
      0x3f, 0x7a, 0x7b, 0xa6, 0xa7] then none
  else if op ∈ [0x05, 0x06, 0x07, 0x08, 0x09, 0x0b, 0x0e, 0x77, 0xa0, 0xa1, 0xa2, 0xa8, 0xa9, 0xaa]
    then some (false, .none)
  else if 0x30 ≤ op ∧ op < 0x38 then some (false, .none)
  else if 0x80 ≤ op ∧ op < 0x90 then some (false, .rel32)
  else if 0xc8 ≤ op ∧ op < 0xd0 then some (false, .none)
  else if op ∈ [0x70, 0x71, 0x72, 0x73, 0xa4, 0xac, 0xba, 0xc2, 0xc4, 0xc5, 0xc6] then some (true, .b)
  else some (true, .none)

/-- Opcodes whose `ModRM.reg` selects the instruction. -/
def isGroup (map : Map) (op : Nat) : Bool :=
  match map with
  | .one => op ∈ [0x80, 0x81, 0x83, 0x8f, 0xc0, 0xc1, 0xc6, 0xc7, 0xd0, 0xd1, 0xd2, 0xd3, 0xf6, 0xf7,
      0xfe, 0xff] || (0xd8 ≤ op && op < 0xe0)
  | .twoByte => op ∈ [0x00, 0x01, 0x18, 0x19, 0x1a, 0x1b, 0x1c, 0x1d, 0x1e, 0x1f, 0x71, 0x72, 0x73,
      0xae, 0xba, 0xc7]
  | _ => false

/-- Opcodes whose register form (`mod = 3`) the form names by `ModRM.rm` as well as `ModRM.reg`;
the form uses it only for opcodes that are also in `isGroup`. -/
def wholeModRM (map : Map) (op : Nat) : Bool :=
  match map with
  | .one => 0xd8 ≤ op && op < 0xe0
  | .twoByte => op ∈ [0x01, 0x1e, 0xae]
  | _ => false

/-- Legacy prefixes. -/
def isLegacyPrefix (b : Nat) : Bool :=
  b ∈ [0x26, 0x2e, 0x36, 0x3e, 0x64, 0x65, 0x66, 0x67, 0xf0, 0xf2, 0xf3]

/-- Collect legacy prefixes, at most the supplied bound (`decode` passes 14), structural on it. -/
def prefixes (get : Nat → Option Nat) : Nat → Nat → List Nat → List Nat × Nat
  | 0, i, acc => (acc.reverse, i)
  | n + 1, i, acc =>
    match get i with
    | some b => if isLegacyPrefix b then prefixes get n (i + 1) (b :: acc) else (acc.reverse, i)
    | none => (acc.reverse, i)

/-- A little-endian value of `n` bytes at `at_`. -/
def readLE (get : Nat → Option Nat) (at_ : Nat) : Nat → Option Nat
  | 0 => some 0
  | n + 1 => do
    let b ← get at_
    let rest ← readLE get (at_ + 1) n
    pure (b + 256 * rest)

/-- A decoded `ModRM` operand: the byte, the addressing form's name, the bytes of `ModRM`, `SIB`
and displacement, and the displacement of a `rip`-relative operand. -/
structure ModRM where
  byte : Nat
  kind : String
  tail : Nat
  ripDisp : Option Nat

def ModRM.md (m : ModRM) : Nat := m.byte / 64
def ModRM.reg (m : ModRM) : Nat := m.byte / 8 % 8
def ModRM.rm (m : ModRM) : Nat := m.byte % 8

/-- The `ModRM` operand at `at_`. With `REX.X` set, `SIB.index = 4` names `r12`; without it, no
index. -/
def modrmTail (get : Nat → Option Nat) (rexX : Bool) (at_ : Nat) : Option ModRM := do
  let m ← get at_
  let md := m / 64
  let rm := m % 8
  if md = 3 then return ⟨m, "r", 1, none⟩
  if rm = 4 then
    let sib ← get (at_ + 1)
    let base := sib % 8
    let index := (sib / 8) % 8
    let idx := if index = 4 ∧ !rexX then "" else "+index"
    if md = 0 ∧ base = 5 then return ⟨m, s!"m:sib-nobase{idx}+d32", 6, none⟩
    let disp := if md = 1 then 1 else if md = 2 then 4 else 0
    let d := if disp = 0 then "" else s!"+d{disp * 8}"
    return ⟨m, s!"m:sib{idx}{d}", 2 + disp, none⟩
  if md = 0 ∧ rm = 5 then return ⟨m, "m:rip+d32", 5, some (← readLE get (at_ + 1) 4)⟩
  let disp := if md = 1 then 1 else if md = 2 then 4 else 0
  let d := if disp = 0 then "" else s!"+d{disp * 8}"
  return ⟨m, s!"m:base{d}", 1 + disp, none⟩

/-- Immediate width in bytes, by shape. Where the width depends on the operand size (`z`, `v`,
`testZ`), `REX.W` takes precedence over the `66` operand-size prefix; `moffs` depends on the
address size only. -/
def immBytes (imm : Imm) (opsize16 rexW addr32 : Bool) (reg : Nat) : Nat :=
  match imm with
  | .none => 0
  | .b => 1
  | .w => 2
  | .z => if opsize16 && !rexW then 2 else 4
  | .v => if rexW then 8 else if opsize16 then 2 else 4
  | .wb => 3
  | .moffs => if addr32 then 4 else 8
  | .rel32 => 4
  | .testB => if reg < 2 then 1 else 0
  | .testZ => if reg < 2 then (if opsize16 && !rexW then 2 else 4) else 0

/-- The control flow of a decoded instruction ending at `next`, with immediate `imm` of `n` bytes. -/
def flowOf (map : Map) (op : Nat) (reg : Nat) (next imm n : Nat) : Flow :=
  let rel := addSigned next (signed imm n)
  match map with
  | .one =>
    if 0x70 ≤ op ∧ op < 0x80 ∨ 0xe0 ≤ op ∧ op < 0xe4 then .branch rel
    else if op = 0xeb ∨ op = 0xe9 then .jump rel
    else if op = 0xe8 then .call rel
    else if op ∈ [0xc2, 0xc3, 0xca, 0xcb, 0xcf] then .ret
    else if op ∈ [0xf4, 0xcc, 0xf1] then .stop
    else if op = 0xcd then .syscall
    else if op = 0xff ∧ (reg = 2 ∨ reg = 3) then .indirectCall
    else if op = 0xff ∧ (reg = 4 ∨ reg = 5) then .indirectJump
    else .next
  | .twoByte =>
    if 0x80 ≤ op ∧ op < 0x90 then .branch rel
    else if op = 0x05 ∨ op = 0x34 then .syscall
    else if op ∈ [0x0b, 0xb9, 0xff] then .stop
    else .next
  | _ => .next

/-- Opcodes that read or write `rax` without naming it in `ModRM`: the accumulator forms of the ALU
group, `cwde`/`cdq`, `lahf`, `moffs` moves, string and port I/O, `xlat`, `mul`/`div`; `syscall`,
`rdtsc`, `rdmsr`, `rdpmc`, `sysenter`, `getsec`, `cpuid`, `cmpxchg`, `cmpxchg8b`; and every register form of
`0f 01` (`monitor`, `mwait`, `xgetbv`, `rdpkru`, `wrpkru`, `rdtscp`, ...). -/
def implicitRax (map : Map) (op : Nat) (m : Option ModRM) : Bool :=
  let reg := (m.map ModRM.reg).getD 0
  match map with
  | .one => (op < 0x40 && (op % 8 = 4 || op % 8 = 5)) || op ∈ [0x98, 0x99, 0x9e, 0x9f, 0xa0, 0xa1,
      0xa2, 0xa3, 0xa8, 0xa9, 0xaa, 0xab, 0xac, 0xad, 0xae, 0xaf, 0xd7, 0xe4, 0xe5, 0xe6, 0xe7,
      0xec, 0xed, 0xee, 0xef, 0x6c, 0x6d] || ((op = 0xf6 || op = 0xf7) && 4 ≤ reg)
  | .twoByte => op ∈ [0x05, 0x31, 0x32, 0x33, 0xa2, 0xb0, 0xb1, 0x34, 0x37] || (op = 0xc7 && reg = 1) ||
      (op = 0x01 && m.map ModRM.md == some 3)
  | _ => false

/-- Opcodes whose `ModRM.reg` names a byte register: the `r/m8, r8` and `r8, r/m8` forms of the ALU
group, `test`, `xchg`, `mov`; `cmpxchg` and `xadd` on bytes. -/
def byteReg (map : Map) (op : Nat) : Bool :=
  match map with
  | .one => (op < 0x40 && (op % 8 == 0 || op % 8 == 2)) || op ∈ [0x84, 0x86, 0x88, 0x8a]
  | .twoByte => op == 0xb0 || op == 0xc0
  | _ => false

/-- Opcodes whose register-form `ModRM.rm` names a byte register: those of `byteReg`, the byte
groups (`80`, `c0`, `c6`, `d0`, `d2`, `f6`, `fe`), `setcc`, `movzx`/`movsx` from a byte. -/
def byteRm (map : Map) (op : Nat) : Bool :=
  byteReg map op || match map with
  | .one => op ∈ [0x80, 0xc0, 0xc6, 0xd0, 0xd2, 0xf6, 0xfe]
  | .twoByte => (0x90 ≤ op && op < 0xa0) || op == 0xb6 || op == 0xbe
  | _ => false

/-- Two-byte opcodes whose `ModRM.reg` names a vector register, XMM or MMX by the prefix (MMX for
some without one, such as `movd %eax, %mm0`, `0f 6e c0`, and for `movdq2q`, `f2 0f d6`), or a
general register the instruction only reads: `78`/`79` without a prefix are
`vmread`/`vmwrite`, whose `reg` is a source. Excluded are those whose `reg` is a general register
the instruction writes (`cvttss2si`/`cvtss2si` `2c`/`2d`, `movmskps` `50`, `pextrw` `c5`,
`pmovmskb` `d7`). -/
def xmmReg (map : Map) (op : Nat) : Bool :=
  map == .twoByte && ((0x10 ≤ op && op < 0x18) || op ∈ [0x28, 0x29, 0x2a, 0x2b, 0x2e, 0x2f] ||
    (0x51 ≤ op && op < 0x80 && op != 0x77) || op == 0xc2 || op == 0xc6 ||
    (0xd1 ≤ op && op < 0x100 && op != 0xd7 && op != 0xf0 && op != 0xff))

/-- The effect on `rax`. `mov $imm, %eax` (`b8`, `c7 /0` on `eax`) and an `xor`/`sub` (`31`, `33`,
`29`, `2b`) of the accumulator with itself (`ModRM` `c0`, no `REX.R`/`REX.B`) without the `66` prefix
set it (with `66` and no `REX.W` they write `ax` only and keep `rax`'s upper bits; with `66` the
heuristic does not recognize them even under `REX.W`, and they count as changing it);
any instruction naming `rax` in `ModRM` (register 0 in `reg` unless the opcode is a group or `reg`
is a vector register (`xmmReg`), in `rm` in register form; or `ah`, register 4 of a byte operand
without a `REX` prefix) or in the opcode, any implicit `rax` use, any call and any system call may
change it.
`rex` is `none` without a `REX` prefix. -/
def numberOf (map : Map) (op : Nat) (opsize16 : Bool) (rex : Option Nat) (m : Option ModRM)
    (flow : Flow) (imm n : Nat) : NumberEffect :=
  let noRex := rex.isNone
  let rex := rex.getD 0
  let rexW := rex / 8 % 2 == 1
  let rexR := rex / 4 % 2 == 1
  let rexB := rex % 2 == 1
  let raxInRm := match m with
    | some m => m.md == 3 && (m.rm == 0 && !rexB || m.rm == 4 && noRex && byteRm map op)
    | none => false
  -- For group opcodes `ModRM.reg` selects the instruction; it names a register otherwise.
  let raxInReg := match m with
    | some m => !isGroup map op && !xmmReg map op &&
        (m.reg == 0 && !rexR || m.reg == 4 && noRex && byteReg map op)
    | none => false
  let sext := if rexW && n == 4 && 2 ^ 31 ≤ imm then imm + (2 ^ 64 - 2 ^ 32) else imm
  if map == .one && op == 0xb8 && !rexB && 4 ≤ n then .sets imm
  else if map == .one && op == 0xc7 && raxInRm && m.map ModRM.reg == some 0 && n == 4 then .sets sext
  else if map == .one && (op == 0x31 || op == 0x33 || op == 0x29 || op == 0x2b) && !opsize16 &&
      m.map ModRM.byte == some 0xc0 && !rexR && !rexB then .sets 0
  else match flow with
    | .call _ | .indirectCall | .syscall => .clobbers
    | _ =>
      let inOpcode : Bool := map == .one && (op % 8 == 0 && !rexB &&
          (0x50 ≤ op && op < 0x60 || 0xb0 ≤ op && op < 0xc0) ||
          0x90 ≤ op && op < 0x98 && (op != 0x90 || rexB) || op == 0xb4 && noRex) ||
          map == .twoByte && op == 0xc8 && !rexB
      if raxInRm || raxInReg || inOpcode || implicitRax map op m then .clobbers
      else .keeps

/-- Decode the instruction at `start`: its form, length, flow, computed addresses and effect on
`rax`, or `none` when the bytes are outside the tables. -/
def decode (get : Nat → Option Nat) (start : Nat) : Option Insn := do
  let (pfx, i) := prefixes get 14 start []
  let b ← get i
  let (rex, i) := if 0x40 ≤ b ∧ b < 0x50 then (some b, i + 1) else (none, i)
  let rexW := match rex with | some r => r / 8 % 2 = 1 | none => false
  let op ← get i
  if op = 0xc4 ∨ op = 0xc5 ∨ op = 0x62 ∨ (0x40 ≤ op ∧ op < 0x50) ∨ isLegacyPrefix op then none
  let (map, op, i, entry) ←
    if op = 0x0f then do
      let op2 ← get (i + 1)
      if op2 = 0x38 then
        let op3 ← get (i + 2)
        pure (Map.three38, op3, i + 3, some (true, Imm.none))
      else if op2 = 0x3a then
        let op3 ← get (i + 2)
        pure (Map.three3A, op3, i + 3, some (true, Imm.b))
      else pure (Map.twoByte, op2, i + 2, twoByte op2)
    else pure (Map.one, op, i + 1, oneByte op)
  let (hasModRM, imm) ← entry
  let opsize16 := pfx.contains 0x66
  let addr32 := pfx.contains 0x67
  let rexX := match rex with | some r => r / 2 % 2 = 1 | none => false
  let m ← if hasModRM then some <$> modrmTail get rexX i else pure none
  let reg := (m.map ModRM.reg).getD 0
  if map = .one ∧ op = 0x8f ∧ reg ≠ 0 then none -- XOP
  let tail := (m.map ModRM.tail).getD 0
  let n := immBytes imm opsize16 rexW addr32 reg
  let length := i + tail - start + n
  if 15 < length then none
  -- Every byte of the instruction is present (a truncated displacement is not an instruction).
  if !(List.range length).all fun k => (get (start + k)).isSome then none
  let immValue ← readLE get (i + tail) n
  let next := start + length
  let pfxText := String.intercalate "" (pfx.map fun p => hex2 p ++ " ")
  let rexText := match rex with
    | some r => if r / 8 % 2 = 1 then "W " else "REX "
    | none => ""
  let rexB := match rex with | some r => r % 2 == 1 | none => false
  let digit := match m with
    | none => ""
    | some m =>
      if isGroup map op then
        if m.kind = "r" ∧ wholeModRM map op then s!" /{m.reg} rm={m.rm}" else s!" /{m.reg}"
      else " /r"
  let operand := match m with | some m => " " ++ m.kind | none => ""
  let immText := if n = 0 then "" else s!" i{n * 8}"
  let xchg := if map == .one && op == 0x90 && rexB then " rex.b" else ""
  let flow := flowOf map op reg next immValue n
  let rip := (m.bind ModRM.ripDisp).map fun d => addSigned next (signed d 4)
  let absolute := if (n == 4 || n == 8) && flow == .next then [immValue] else []
  return {
    address := start, length, known := true, flow
    form := s!"{pfxText}{rexText}{map.render}{hex2 op}{digit}{operand}{immText}{xchg}"
    constants := rip.toList ++ absolute
    number := numberOf map op opsize16 rex m flow immValue n }

/-- Linear sweep over `[start, stop)`, at most `budget` instructions (the caller passes the byte
count, which bounds them since every step consumes at least one byte). An undecodable byte is
recorded as `undecoded <byte>` and the sweep resumes at the next byte. -/
def sweep (get : Nat → Option Nat) (stop : Nat) : Nat → Nat → List Insn → List Insn
  | 0, _, acc => acc.reverse
  | budget + 1, i, acc =>
    if stop ≤ i then acc.reverse
    else
      let bounded := fun j => if j < stop then get j else none
      match decode bounded i with
      | some d => sweep get stop budget (i + d.length) (d :: acc)
      | none => sweep get stop budget (i + 1)
          ({ address := i, length := 1, form := s!"undecoded {hex2 ((get i).getD 0)}", known := false,
             flow := .stop, constants := [], number := .clobbers } :: acc)

/-- The instructions at `[lo, hi)` read through `get`, in address order. -/
def insns (get : Nat → Option Nat) (lo hi : Nat) : List Insn :=
  sweep get hi (hi - lo) lo []

end Concrete.NativeImage.Census.X86_64
