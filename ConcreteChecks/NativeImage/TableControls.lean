import ConcreteChecks.NativeImage.ImageClaims

/-!
# Controls of the table O-IW is stated against (R-0754, milestone 2)

`Arm64Claim.linkedTable` is the diagnostic table the image's return handler dispatches: for each
word `256 + i`, the extent the handler's `write_all` call writes, which must be the extent of the
image's `site{i}` object (`Arm64Claim.siteExtents`, over `ElfSymbols.placedNamed`), and the
invalid-word arm for the word after the last. On the committed `trap` LCB image it is the four
rendered lines (`ImageClaims.trapLcb_linkedTable`). Each control below changes one thing in an
in-memory copy of that image (`ElfControls.patch`; file offsets from its section and symbol tables:
`.symtab` at `0x850`, 24-byte entries, `site0` entry 33 at `0xB68`, `site1` entry 37 at `0xBC8`,
`bad` entry 46 at `0xCA0`, the `.data` section header at `0x12F0`) and the kernel evaluates the
table to `none`:

- `redirected_refused` (Codex, round 6, finding 2): arm 1's `add x0, x0, #0x750` (`site1`), at
  `0x210600`, becomes `add x0, x0, #0x710` (`site0`). The handler writes `site0`'s line for the word
  `257`, not `site1`'s symbol extent. A table read from the named data extents alone, as before
  round 7, is unchanged by this patch and was the rendered one;
- `overlap_refused`: the same patch and `site1`'s value moved to `site0`'s, so every arm writes its
  symbol's extent but two extents coincide;
- `duplicate_refused`: `bad` renamed `site0` (its name offset set to `site0`'s), so two symbols
  share the name `site0`; the lookup is ambiguous (`ElfSymbols.Lookup.ambiguous`), not absent, and
  the four distinct names are those of the image;
- `gap_refused`: `site1` renamed `ite1`, so the `site` names are `site0`, `site2` and `site3`;
  `site1` is absent (and the handler's arm for `257` is a diagnostic arm, not the invalid-word arm);
- `undefined_refused`: `site0`'s section index set to `SHN_UNDEF`;
- `textSection_refused`: `site0`'s section index set to `.text`'s, an executable section;
- `outOfSection_refused`: the `.data` section's size cut to `0xff` bytes, so `site3`'s extent ends
  one byte past it.
-/

namespace ConcreteChecks.NativeImage.TableControls

open Concrete.NativeImage Concrete.NativeImage.Arm64Claim
open Concrete.NativeImage.Elf64 (LEBytes readLEFrom)
open ConcreteChecks.NativeImage.Fixtures (aarch64Linux_trap_lcb)
open ConcreteChecks.NativeImage.ElfControls (patch)

/-- The table of `bytes`. -/
def tableOf (bytes : LEBytes) : Option (List (List UInt8)) := linkedTableWith bytes.length bytes.get

/-- The fields each control changes, as the committed image holds them: arm 1's address word, the
name offsets of `site0`, `site1` and `bad`, the section indices of `site0`, `site1`'s value and the
`.data` section's size. -/
theorem trap_fields :
    readLEFrom aarch64Linux_trap_lcb.get 0x600 4 = 0x911d4000 ∧
    readLEFrom aarch64Linux_trap_lcb.get 0xB6E 2 = 2 ∧
    readLEFrom aarch64Linux_trap_lcb.get 0xBD0 8 = 0x220750 ∧
    readLEFrom aarch64Linux_trap_lcb.get 0x1310 8 = 0x127 ∧
    readLEFrom aarch64Linux_trap_lcb.get 0xB70 8 = 0x220710 := by
  decide +kernel

/-- `add x0, x0, #0x710`. -/
def addSite0 : Nat := 0x911c4000

def redirected : LEBytes := patch aarch64Linux_trap_lcb 0x600 4 addSite0

theorem redirected_refused : tableOf redirected = none := by decide +kernel

/-- The patch is in `.text`: the redirected image's `site` objects are the committed image's, so a
table read from them alone cannot tell the two apart. -/
theorem redirected_sites :
    (ElfSymbols.table redirected.length redirected.get).bind siteExtents =
      (ElfSymbols.table aarch64Linux_trap_lcb.length aarch64Linux_trap_lcb.get).bind siteExtents := by
  decide +kernel

theorem overlap_refused : tableOf (patch redirected 0xBD0 8 0x220710) = none := by decide +kernel

theorem duplicate_refused :
    tableOf (patch aarch64Linux_trap_lcb 0xCA0 4 (readLEFrom aarch64Linux_trap_lcb.get 0xB68 4)) =
      none := by
  decide +kernel

theorem gap_refused :
    tableOf (patch aarch64Linux_trap_lcb 0xBC8 4 (readLEFrom aarch64Linux_trap_lcb.get 0xBC8 4 + 1)) =
      none := by
  decide +kernel

theorem undefined_refused : tableOf (patch aarch64Linux_trap_lcb 0xB6E 2 0) = none := by
  decide +kernel

theorem textSection_refused : tableOf (patch aarch64Linux_trap_lcb 0xB6E 2 1) = none := by
  decide +kernel

theorem outOfSection_refused : tableOf (patch aarch64Linux_trap_lcb 0x1310 8 0xff) = none := by
  decide +kernel

end ConcreteChecks.NativeImage.TableControls
