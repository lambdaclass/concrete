import Concrete.NativeImage.Elf64

/-!
# The symbol table of an ELF64 image (R-0754, milestone 2)

The loader reads only the program headers (`Elf64.parseWith`). The open native obligation O-IW
(`Arm64Claim.ImageReturnWords`) names two things in the linked image that the loader does not see:
the extent of `concrete_body`, which `main` calls, and the data objects `site0`, `site1`, ... that
hold the runtime's diagnostic lines (`Backend.Runtime.qbeDiagnostics`). This module reads them from
the image's own bytes. It parses the section headers (`e_shoff`, `e_shentsize`, `e_shnum`): each
section's type, flags, address, file offset and size (`Section`); takes the one `SHT_SYMTAB`
section and the `SHT_STRTAB` section it links; and reads each 24-byte symbol entry: its name
(NUL-terminated within the string table), section index, value and size (`table`).

**Refused** by `table` (`none`): a section header size other than 64 bytes; a section header table,
symbol table or string table that does not lie in the file; a `SHT_PROGBITS` section whose file
bytes do not lie in the file; no symbol table or more than one; a symbol entry size other than 24
bytes or a table size that is not a multiple of it; a linked section that is not a string table; a
name offset outside the string table or a name with no NUL before its end.

**A name looked up** (`lookup`) is absent, names exactly one symbol, or is ambiguous (two or more
symbols): the three are distinct, so a caller never reads ambiguity as absence. **A symbol placed
in a section** (`placed`) has a nonzero size, a section index that is neither `SHN_UNDEF` nor
reserved (`SHN_LORESERVE` and above: `SHN_ABS`, `SHN_COMMON`, ...) and names an allocated
(`SHF_ALLOC`) `SHT_PROGBITS` section that is executable (`SHF_EXECINSTR`) exactly when asked, and
an extent within that section's. Symbol types and bindings are not read.
-/

namespace Concrete.NativeImage.ElfSymbols

open Concrete.NativeImage.Elf64 (readLEFrom)

/-- `SHT_PROGBITS`. -/
def SHT_PROGBITS : Nat := 1
/-- `SHT_SYMTAB`. -/
def SHT_SYMTAB : Nat := 2
/-- `SHT_STRTAB`. -/
def SHT_STRTAB : Nat := 3
/-- `SHF_ALLOC` (bit 1) and `SHF_EXECINSTR` (bit 2) of `sh_flags`. -/
def SHF_ALLOC_BIT : Nat := 1
def SHF_EXECINSTR_BIT : Nat := 2
/-- `SHN_LORESERVE`: section indices from here on are reserved. -/
def SHN_LORESERVE : Nat := 0xff00

/-- A section header: its type, flags, address, file offset and size. -/
structure Section where
  type : Nat
  flags : Nat
  address : Nat
  offset : Nat
  size : Nat
  deriving Repr

/-- A symbol: its name's bytes (without the NUL), section index (`st_shndx`), value and size. -/
structure Symbol where
  name : List UInt8
  shndx : Nat
  value : Nat
  size : Nat
  deriving DecidableEq, Repr

/-- The sections and symbols of an image. -/
structure Table where
  sections : List Section
  symbols : List Symbol
  deriving Repr

/-- The bytes of the NUL-terminated name at `off`, which must end within `n` bytes. -/
def nameAt (get : Nat → Option UInt8) (off : Nat) : Nat → Option (List UInt8)
  | 0 => none
  | n + 1 =>
    match get off with
    | some 0 => some []
    | some b => (nameAt get (off + 1) n).map (b :: ·)
    | none => none

/-- **The sections and symbol table of the image with bytes `get` of length `len`**, the symbols in
table order. -/
def table (len : Nat) (get : Nat → Option UInt8) : Option Table :=
  let field := readLEFrom get
  let shoff := field 0x28 8
  let shnum := field 0x3C 2
  let header (i : Nat) := shoff + i * 64
  if field 0x3A 2 ≠ 64 ∨ len < shoff + shnum * 64 then none else
  let sections := (List.range shnum).map fun i =>
    (⟨field (header i + 4) 4, field (header i + 8) 8, field (header i + 16) 8,
      field (header i + 24) 8, field (header i + 32) 8⟩ : Section)
  if sections.any (fun s => s.type = SHT_PROGBITS ∧ len < s.offset + s.size) then none else
  match (List.range shnum).filter (fun i => field (header i + 4) 4 = SHT_SYMTAB) with
  | [i] =>
    let off := field (header i + 24) 8
    let size := field (header i + 32) 8
    let link := field (header i + 40) 4
    if field (header i + 56) 8 ≠ 24 ∨ size % 24 ≠ 0 ∨ len < off + size ∨ shnum ≤ link ∨
        field (header link + 4) 4 ≠ SHT_STRTAB then none else
    let strings := field (header link + 24) 8
    let stringsSize := field (header link + 32) 8
    if len < strings + stringsSize then none else
    ((List.range (size / 24)).mapM fun k =>
      let entry := off + k * 24
      let name := field entry 4
      if stringsSize ≤ name then none else
      (nameAt get (strings + name) (stringsSize - name)).map fun bytes =>
        ⟨bytes, field (entry + 6) 2, field (entry + 8) 8, field (entry + 16) 8⟩).map
      (⟨sections, ·⟩)
  | _ => none

/-- A name looked up in a table. -/
inductive Lookup where
  | absent
  | unique (s : Symbol)
  | ambiguous
  deriving Repr

/-- **Look `name` up**: absent, the one symbol with that name, or ambiguous. -/
def lookup (t : Table) (name : String) : Lookup :=
  match t.symbols.filter (·.name = name.toUTF8.toList) with
  | [] => .absent
  | [s] => .unique s
  | _ => .ambiguous

/-- **`s` is placed** in an allocated `SHT_PROGBITS` section, executable exactly when `code`: a
nonzero size, a section index neither undefined nor reserved, and an extent within the section's. -/
def placed (t : Table) (code : Bool) (s : Symbol) : Bool :=
  decide (0 < s.size) && decide (s.shndx ≠ 0) && decide (s.shndx < SHN_LORESERVE) &&
    match t.sections[s.shndx]? with
    | some sec =>
      decide (sec.type = SHT_PROGBITS) && sec.flags.testBit SHF_ALLOC_BIT &&
        sec.flags.testBit SHF_EXECINSTR_BIT == code &&
        decide (sec.address ≤ s.value) && decide (s.value + s.size ≤ sec.address + sec.size)
    | none => false

/-- **The placed symbol `name`**: the one symbol with that name, if it is placed (`placed`,
executable exactly when `code`); `none` if the name is absent or ambiguous or the symbol is not
placed. -/
def placedNamed (t : Table) (code : Bool) (name : String) : Option Symbol :=
  match lookup t name with
  | .unique s => if placed t code s then some s else none
  | _ => none

end Concrete.NativeImage.ElfSymbols
