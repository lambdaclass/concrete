import Concrete.NativeImage.Elf64

/-!
# The symbol table of an ELF64 image (R-0754, milestone 2)

The loader reads only the program headers (`Elf64.parseWith`). The open native obligation O-IW
(`Arm64Claim.ImageReturnWords`) names two things in the linked image that the loader does not see:
the address of `concrete_body`, which `main` calls, and the diagnostic lines of the runtime's trap
table, the data objects `site0`, `site1`, ... that `Backend.Runtime.qbeDiagnostics` defines. This
module reads them from the image's own bytes. It parses the section headers (`e_shoff`,
`e_shentsize`, `e_shnum`), takes the one `SHT_SYMTAB` section and the `SHT_STRTAB` section it links,
and reads each 24-byte symbol entry: its name (NUL-terminated within the string table), value and
size (`symbols`).

**Refused** (`none`): a section header size other than 64 bytes; a section header table, symbol
table or string table that does not lie in the file; no symbol table or more than one; a symbol
entry size other than 24 bytes or a table size that is not a multiple of it; a linked section that
is not a string table; a name offset outside the string table or a name with no NUL before its
end. A name looked up (`symbolNamed`) must name exactly one symbol. Symbol types, bindings and
section indices are not read: a symbol is located only by its value, which `Arm64Claim` reads in the
loaded memory.
-/

namespace Concrete.NativeImage.ElfSymbols

open Concrete.NativeImage.Elf64 (readLEFrom)

/-- `SHT_SYMTAB`. -/
def SHT_SYMTAB : Nat := 2
/-- `SHT_STRTAB`. -/
def SHT_STRTAB : Nat := 3

/-- A symbol: its name's bytes (without the NUL), value and size. -/
structure Symbol where
  name : List UInt8
  value : Nat
  size : Nat
  deriving DecidableEq, Repr

/-- The bytes of the NUL-terminated name at `off`, which must end within `n` bytes. -/
def nameAt (get : Nat → Option UInt8) (off : Nat) : Nat → Option (List UInt8)
  | 0 => none
  | n + 1 =>
    match get off with
    | some 0 => some []
    | some b => (nameAt get (off + 1) n).map (b :: ·)
    | none => none

/-- **The symbol table of the image with bytes `get` of length `len`**, in table order. -/
def symbols (len : Nat) (get : Nat → Option UInt8) : Option (List Symbol) :=
  let field := readLEFrom get
  let shoff := field 0x28 8
  let shnum := field 0x3C 2
  let header (i : Nat) := shoff + i * 64
  if field 0x3A 2 ≠ 64 ∨ len < shoff + shnum * 64 then none else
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
    (List.range (size / 24)).mapM fun k =>
      let entry := off + k * 24
      let name := field entry 4
      if stringsSize ≤ name then none else
      (nameAt get (strings + name) (stringsSize - name)).map fun bytes =>
        ⟨bytes, field (entry + 8) 8, field (entry + 16) 8⟩
  | _ => none

/-- The one symbol of the table named `name`; `none` if no symbol or several have that name. -/
def symbolNamed (table : List Symbol) (name : String) : Option Symbol :=
  match table.filter (·.name = name.toUTF8.toList) with
  | [s] => some s
  | _ => none

end Concrete.NativeImage.ElfSymbols
