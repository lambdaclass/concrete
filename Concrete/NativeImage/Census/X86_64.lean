/-!
# x86-64 encoding forms for the opcode census (R-0754 M1)

A length decoder for 64-bit mode that splits a byte string into instructions and names each one's
**encoding form**: the legacy prefixes, `REX.W`, the opcode map and opcode, the `ModRM.reg` digit
for group opcodes (and the whole `ModRM` byte for register forms whose `rm` selects the
instruction), the addressing form of a memory operand and the immediate width. Register numbers,
displacements and immediate values are operands and are dropped, so the census counts forms, not
operand choices.

This is census tooling, not the checker's decoder: it fixes the ISA subset from data before a model
is written. Nothing here is trusted by a theorem. Encodings outside the tables (VEX, EVEX, XOP,
3DNow!, invalid opcodes) are reported as `undecoded`, one byte at a time, so the census never
hides them.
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

/-- One-byte opcode table: `some (hasModRM, imm)`, `none` for opcodes invalid in 64-bit mode or
outside the census tables. Prefixes and `0F` are handled by the caller. -/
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

/-- Group opcodes whose register form (`mod = 3`) is selected by the whole `ModRM` byte. -/
def wholeModRM (map : Map) (op : Nat) : Bool :=
  match map with
  | .one => 0xd8 ≤ op && op < 0xe0
  | .twoByte => op ∈ [0x01, 0x1e, 0xae]
  | _ => false

/-- A decoded instruction's form and length. -/
structure Decoded where
  form : String
  length : Nat
  deriving Repr

/-- Legacy prefixes. -/
def isLegacyPrefix (b : Nat) : Bool :=
  b ∈ [0x26, 0x2e, 0x36, 0x3e, 0x64, 0x65, 0x66, 0x67, 0xf0, 0xf2, 0xf3]

/-- Collect legacy prefixes (at most 14), structural on the bound. -/
def prefixes (get : Nat → Option Nat) : Nat → Nat → List Nat → List Nat × Nat
  | 0, i, acc => (acc.reverse, i)
  | n + 1, i, acc =>
    match get i with
    | some b => if isLegacyPrefix b then prefixes get n (i + 1) (b :: acc) else (acc.reverse, i)
    | none => (acc.reverse, i)

/-- Bytes of `ModRM` plus `SIB` plus displacement, and the addressing-form name. -/
def modrmTail (get : Nat → Option Nat) (at_ : Nat) : Option (Nat × String × Nat) := do
  let m ← get at_
  let md := m / 64
  let rm := m % 8
  if md = 3 then return (m, "r", 1)
  if rm = 4 then
    let sib ← get (at_ + 1)
    let base := sib % 8
    let index := (sib / 8) % 8
    let idx := if index = 4 then "" else "+index"
    if md = 0 ∧ base = 5 then return (m, s!"m:sib-nobase{idx}+d32", 6)
    let disp := if md = 1 then 1 else if md = 2 then 4 else 0
    let d := if disp = 0 then "" else s!"+d{disp * 8}"
    return (m, s!"m:sib{idx}{d}", 2 + disp)
  if md = 0 ∧ rm = 5 then return (m, "m:rip+d32", 5)
  let disp := if md = 1 then 1 else if md = 2 then 4 else 0
  let d := if disp = 0 then "" else s!"+d{disp * 8}"
  return (m, s!"m:base{d}", 1 + disp)

/-- Immediate width in bytes. -/
def immBytes (imm : Imm) (opsize16 rexW addr32 : Bool) (reg : Nat) : Nat :=
  match imm with
  | .none => 0
  | .b => 1
  | .w => 2
  | .z => if opsize16 then 2 else 4
  | .v => if rexW then 8 else if opsize16 then 2 else 4
  | .wb => 3
  | .moffs => if addr32 then 4 else 8
  | .rel32 => 4
  | .testB => if reg < 2 then 1 else 0
  | .testZ => if reg < 2 then (if opsize16 then 2 else 4) else 0

/-- Decode the instruction at `start`: its form and length, or `none` when the bytes are outside
the tables. -/
def decode (get : Nat → Option Nat) (start : Nat) : Option Decoded := do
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
  let (modrm, kind, tail) ←
    if hasModRM then modrmTail get i else pure (0, "", 0)
  let reg := modrm / 8 % 8
  if map = .one ∧ op = 0x8f ∧ reg ≠ 0 then none -- XOP
  let n := immBytes imm opsize16 rexW addr32 reg
  let length := i + tail + n - start
  if 15 < length then none
  -- every byte of the instruction must exist
  let _ ← get (start + length - 1)
  let pfxText := String.intercalate "" (pfx.map fun p => hex2 p ++ " ")
  let w := if rexW then "W " else ""
  let digit :=
    if !hasModRM then ""
    else if isGroup map op then
      if kind = "r" ∧ wholeModRM map op then s!" /{reg} rm={modrm % 8}" else s!" /{reg}"
    else " /r"
  let operand := if hasModRM then " " ++ kind else ""
  let immText := if n = 0 then "" else s!" i{n * 8}"
  return ⟨s!"{pfxText}{w}{map.render}{hex2 op}{digit}{operand}{immText}", length⟩

/-- Linear sweep over `bytes` from index `start`, at most `budget` instructions (the caller passes
the byte count, which bounds them since every step consumes at least one byte). An undecodable
byte is recorded as `undecoded <byte>` and the sweep resumes at the next byte. -/
def sweep (get : Nat → Option Nat) (stop : Nat) : Nat → Nat → List String → List String
  | 0, _, acc => acc.reverse
  | budget + 1, i, acc =>
    if stop ≤ i then acc.reverse
    else
      let bounded := fun j => if j < stop then get j else none
      match decode bounded i with
      | some d => sweep get stop budget (i + d.length) (d.form :: acc)
      | none => sweep get stop budget (i + 1) (s!"undecoded {hex2 ((get i).getD 0)}" :: acc)

/-- The forms of the instructions in `bytes[lo, hi)`, in address order. -/
def forms (bytes : ByteArray) (lo hi : Nat) : List String :=
  sweep (fun j => (bytes.data[j]?).map UInt8.toNat) hi (hi - lo) lo []

end Concrete.NativeImage.Census.X86_64
