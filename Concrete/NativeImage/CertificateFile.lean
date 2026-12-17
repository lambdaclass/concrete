import Concrete.NativeImage.ImageReplay
import Concrete.NativeImage.ImageBackend
import Concrete.NativeImage.CertificateText
import Concrete.Driver.Project
import Concrete.Native.Policy

/-!
# The detached image certificate (R-0754, milestone 3, part C; done-when (3))

A file beside each checked aarch64-linux executable, written by `write` and read by `parse`, in
the ASCII text layer of `CertificateText` (lines of tokens, each line ended by a newline):

```
concrete-image-certificate 2
image <digest>
target aarch64-linux
profiles 4096 16384 65536
backend lcb|llvm
inventory <digest>
route checked|unchecked
source <digest>
source-path <bytes in hexadecimal, or ->
project absent|<digest>
lcb-image none|<digest>
lcb-certificate none|<digest>
observation <status> <stderr bytes in hexadecimal, or ->
window <bytes>
bound <steps>
ending stop|writeAll <lcb|llvm> <code>
rows <count>
row <index> <address> <instruction>
```

**The binding** (`Binding`, lines 2 to 12). Every digest is an evidence digest (`Evidence.Digest`,
SHA-256 of a domain-separated preimage of the bytes, `Digest.sha`, by its list form
`Digest.shaList`), written as its 32 bytes in hexadecimal, the digests the receipts record; no
line holds the raw SHA-256 of the image's bytes:
- `image`: the digest, in the `executable` domain, of the image's bytes (`imageDigest`; the bytes
  `Arm64Claim.bytesOf` gives of the `LEBytes` that `check` reads). For an image read from a file it
  is `Digest.sha .executable` of the file (`imageDigest_ofByteArray`), the executable digest the
  receipt's native digests record (`Evidence.Replay.NativeDigests`);
- `target`: the checked target; `profiles`: the page sizes of the profiles `check` runs under
  (`Elf64.arm64Profiles`);
- `backend`: the backend the image's code shows (`ImageBackend.imageBackend`): the one backend
  whose `write_all`, the code `check` compares at a `writeAll` ending, the loaded image holds, at
  any address. No label is its source: the labels are compared with it. The build's published
  `sha256sum` inventory (`<backend>.link.sha256`, `Native.Trace.inventory`) must name the same
  backend for the image (`listedBackend`: the one backend whose image name, `llvm.exe` or
  `lcb.exe`, it lists with the SHA-256 of the image's bytes), and so must a `writeAll` ending
  (`endingAgrees`); and `inventory`: the digest, in the `inventory` domain, of that inventory's
  bytes. **Limit:** nothing here is signed. The verifier does not authenticate the inventory, so
  it accepts a set of files that someone rewrote together consistently with the image's code: that
  the inventory is the build's is the publication's (`Native.inventory_lists`), not a check
  `verify` makes. And the backend is read off the code the image holds, not off who wrote it
  (`ImageBackend`);
- `route`: the compilation route (`Interfaces.Route`) of the registered run whose output the image
  links: the committed `trap` images, compiled by the unchecked route, are certified `route
  unchecked`. Neither the image nor the inventory records it, so, like the source and the project,
  the verifier is told it (`Claim.route`) and refuses a file that names another. `concrete build`
  writes its selection's route and `concrete verify-image` expects `checked`, the one route `concrete
  build` selects; that the image's run was on that route is the image-validated receipt's
  (`Receipt.issue`, which runs the selection's route);
- `source`: the digest, in the `source` domain, of the source file's bytes, and `source-path`: the
  bytes of its path (`Stages.Input.path`), the two the build identity binds
  (`Certificate.IdentityMatches`); `project`: the identity of the project's root manifest
  (`Driver.Project.ManifestIdentity`: `absent` in single-file mode, else the manifest's digest),
  the identity `Certificate.ProjectMatches` binds;
- `lcb-image` and `lcb-certificate` (`Transfer`): for an LLVM image reached by equivalence, the
  digests of the exact LCB image (`executable` domain) and of the bytes of its certificate file
  (`evidence` domain); both `none` otherwise. Milestone 3 part B fills them and verifies them; this
  module defines and reads them, and its verifier refuses every transfer.

**The certificate** (lines 13 onward): the fields of `Arm64Check.Certificate`, one per line, then
the rows in order. A row is its index (from 0), its address in hexadecimal and its form written as
the vendored instruction it stands for (`Form.toInstr`) in the vendored syntax (`formSyntax`: the
constructor of `Arm64.Instr` and its fields in order, enumerations by their constructor names,
registers `x0` to `x31`, `sp`, `xzr`, bit vectors in hexadecimal, an addressing mode `Offset`).
The vendored model has no textual assembly; `formSyntax` is its abstract syntax written out.

**The reader.** `parse` reads the text into a `File` and refuses (`Refusal`): text that is not
lines of tokens, including bytes after the last newline (`.text`); fewer lines than the fields
(`.missing`); a line that is not its field (`.malformed`, with its line number); a version other than
2 (`.version`); a number of row lines other than the `rows` count (`.count`, so an extra line); a
row whose index is not its position (`.order`, so a moved row is refused); an address met before
(`.duplicate`); an instruction that is not one of `check`'s forms (`.form`, by
`Arm64Launch.classify`); and any other text that is not exactly `write` of what it read
(`.noncanonical`, for instance a number with a leading zero). Bytes no field reader reads are
refused at their line before that comparison: a doubled space makes an empty token, and an empty
token, an upper-case hexadecimal digit (`digitOf` reads lower case only) or a carriage return is
not a field's value (`.malformed`, with the line) nor, in a row, an index, an address
(`.malformed`) or a token of a form (`.form`).
`read expected` also refuses a binding other than `expected`, naming the first field that differs.

**The verifier.** `verify` computes the expected binding from the image's bytes and the claim
(the route, the loaded source, the project's identity and the bytes of the build's inventory; no
backend), refusing an input outside SHA-256's domain (`.digest`), an image whose code shows no one
backend (`.backend`), an inventory that lists the image under no image name or under both
(`.inventory`) and one that lists it under the other backend's (`.mislabelled`); reads the file
under it, refusing a `backend` line that is not the derived backend (`.binding .backend`); and runs
`certificateChecks`: the ending's backend, which must be the derived one (`.ending`), `check` on
the image with the certificate read, then the source claim, the
observation the registered source semantics makes of the program the registered frontend reads
from the source (`Certificate.frontend`, `Certificate.sourceObservation`), which the certificate's
expected observation must read as (`ImageReplay.sourceReads`, the check the image replay also
runs). It refuses every transfer (`.transfer`). `issue`, the driver's writer, writes the
certificate the image's bytes determine under that binding when `certificateChecks` accepts it,
and otherwise gives the reason.

**What is proved.**
- `parse_iff`: `parse text = .ok f` exactly when `f`'s rows have distinct addresses and
  `write f = text`, so `parse` and `write` are inverse bijections between the texts the reader
  accepts and the files with distinct addresses. Its parts: `parse_write` (for every file whose
  rows have distinct addresses, `parse (write f) = .ok f`), `write_parse` (`parse text = .ok f →
  write f = text`) and `parse_nodup` (every file `parse` returns has distinct addresses);
- `Arm64Check.check_nodup`: every certificate `check` accepts has distinct addresses, so
  `read_write_of_check`: the reader gives back every certificate `check` accepts, under its binding;
- `verify_sound`: what `verify` accepts is, with no transfer, a certificate `check` accepts on the
  image, read from exactly `write` of it under the binding the inputs determine, whose route is
  the claim's, whose inventory digest is that of the inventory given, and whose backend is the one
  the image's code shows (`ImageBackend.imageBackend`), the one backend under whose image name that
  inventory lists the image's SHA-256 (`Lists`, `inventoryLineOf`) and the backend of the
  certificate's ending if that is a `writeAll`, and whose expected observation reads as the observation the source semantics
  makes of the program the registered frontend reads from the bound source
  (`Certificate.SourceProgram`, `Slice0Source.Execution.observes`); `verify_backend`: for every
  input `verify` accepts, the `backend` label of the file the text gives, the backend the inventory
  names and the ending's backend are all the one the image's code shows; `verify_transfer`: `verify`
  refuses every transfer;
  `verify_issue`: `verify` accepts what `issue` writes; `issue_of_verify`: a text `verify` accepts with
  the certificate the image's bytes determine is what `issue` writes. The format adds no trust: `check_sound`
  applies to the certificate read;
- `lists_join` and `listedDigest_ofByteArray`: an inventory made of `NativePolicy.inventoryLine`s
  lists each of them, and the SHA-256 the verifier computes for an image read from a file is the
  file's `Artifact.Sha256.hashStreaming`, the one `Native.Trace.inventory` renders; with
  `Native.Trace.inventory_lines`, `Native.inventory_lists` gives that the inventory `concrete build`
  publishes lists each built image under its name with that digest, if the image has one
  (`listedDigest` is `none` outside SHA-256's length bound).

The binding is bound by digests: two inputs with equal digests are equal or a SHA-256 collision
(`Evidence.Digest.binding`, premise `P_digest_binding`).
-/

namespace Concrete.NativeImage.CertificateFile

open Arm64
open Concrete.NativeImage.CertificateText
open Concrete.NativeImage.Arm64Launch (Form GReg Base classify classify_toInstr)
open Concrete.NativeImage.Arm64Check (Certificate Ending check)
open Concrete.NativeImage.Elf64 (LEBytes)
open Concrete.NativeImage.ImageBackend (imageBackend kindOf)
open Concrete.Evidence (Digest)

/-! ## Enumerations and registers -/

/-- The token of a value of a type with a `Field` codec. -/
abbrev tok {α : Type} [Field α] (a : α) : Bytes := Field.print a

def widthName : RegWidth → Bytes
  | .W32 => ascii "W32"
  | .W64 => ascii "W64"

instance : Field RegWidth :=
  enumField widthName [.W32, .W64] (by intro a; cases a <;> decide) (by intro a; cases a <;> decide)

def memWidthName : MemWidth → Bytes
  | .B8 => ascii "B8"
  | .H16 => ascii "H16"
  | .W32 => ascii "W32"
  | .X64 => ascii "X64"

instance : Field MemWidth :=
  enumField memWidthName [.B8, .H16, .W32, .X64] (by intro a; cases a <;> decide)
    (by intro a; cases a <;> decide)

def addSubName : AddSubOp → Bytes
  | .ADD => ascii "ADD"
  | .ADDS => ascii "ADDS"
  | .SUB => ascii "SUB"
  | .SUBS => ascii "SUBS"

instance : Field AddSubOp :=
  enumField addSubName [.ADD, .ADDS, .SUB, .SUBS] (by intro a; cases a <;> decide)
    (by intro a; cases a <;> decide)

def logicalName : LogicalOp → Bytes
  | .AND => ascii "AND"
  | .BIC => ascii "BIC"
  | .ORR => ascii "ORR"
  | .ORN => ascii "ORN"
  | .EOR => ascii "EOR"
  | .EON => ascii "EON"
  | .ANDS => ascii "ANDS"
  | .BICS => ascii "BICS"

instance : Field LogicalOp :=
  enumField logicalName [.AND, .BIC, .ORR, .ORN, .EOR, .EON, .ANDS, .BICS]
    (by intro a; cases a <;> decide) (by intro a; cases a <;> decide)

def moveWideName : MoveWideOp → Bytes
  | .MOVN => ascii "MOVN"
  | .MOVZ => ascii "MOVZ"
  | .MOVK => ascii "MOVK"

instance : Field MoveWideOp :=
  enumField moveWideName [.MOVN, .MOVZ, .MOVK] (by intro a; cases a <;> decide)
    (by intro a; cases a <;> decide)

def condSelectName : CondSelectOp → Bytes
  | .CSEL => ascii "CSEL"
  | .CSINC => ascii "CSINC"
  | .CSINV => ascii "CSINV"
  | .CSNEG => ascii "CSNEG"

instance : Field CondSelectOp :=
  enumField condSelectName [.CSEL, .CSINC, .CSINV, .CSNEG] (by intro a; cases a <;> decide)
    (by intro a; cases a <;> decide)

def shiftName : ShiftType → Bytes
  | .LSL => ascii "LSL"
  | .LSR => ascii "LSR"
  | .ASR => ascii "ASR"
  | .ROR => ascii "ROR"

instance : Field ShiftType :=
  enumField shiftName [.LSL, .LSR, .ASR, .ROR] (by intro a; cases a <;> decide)
    (by intro a; cases a <;> decide)

def extendName : ExtendType → Bytes
  | .UXTB => ascii "UXTB"
  | .UXTH => ascii "UXTH"
  | .UXTW => ascii "UXTW"
  | .UXTX => ascii "UXTX"
  | .SXTB => ascii "SXTB"
  | .SXTH => ascii "SXTH"
  | .SXTW => ascii "SXTW"
  | .SXTX => ascii "SXTX"

instance : Field ExtendType :=
  enumField extendName [.UXTB, .UXTH, .UXTW, .UXTX, .SXTB, .SXTH, .SXTW, .SXTX]
    (by intro a; cases a <;> decide) (by intro a; cases a <;> decide)

def condName : CondCode → Bytes
  | .EQ => ascii "EQ"
  | .NE => ascii "NE"
  | .CS => ascii "CS"
  | .CC => ascii "CC"
  | .MI => ascii "MI"
  | .PL => ascii "PL"
  | .VS => ascii "VS"
  | .VC => ascii "VC"
  | .HI => ascii "HI"
  | .LS => ascii "LS"
  | .GE => ascii "GE"
  | .LT => ascii "LT"
  | .GT => ascii "GT"
  | .LE => ascii "LE"
  | .AL => ascii "AL"
  | .NV => ascii "NV"

instance : Field CondCode :=
  enumField condName [.EQ, .NE, .CS, .CC, .MI, .PL, .VS, .VC, .HI, .LS, .GE, .LT, .GT, .LE, .AL, .NV]
    (by intro a; cases a <;> decide) (by intro a; cases a <;> decide)

/-- A register: `x0` to `x31` (`Reg.gpr`), `sp`, `xzr`. -/
def printReg : Reg → Bytes
  | .gpr i => 120 :: numeral 10 i.toNat
  | .sp => ascii "sp"
  | .xzr => ascii "xzr"

def parseReg : Bytes → Option Reg
  | 120 :: rest =>
    match ofNumeral 10 rest with
    | some v => if h : v < 2 ^ 5 then some (.gpr (BitVec.ofNatLT v h)) else none
    | none => if rest = ascii "zr" then some .xzr else none
  | t => if t = ascii "sp" then some .sp else none

instance : Field Reg where
  print := printReg
  parse := parseReg
  parse_print r := by
    cases r with
    | gpr i => simp [printReg, parseReg, ofNumeral_numeral, i.isLt]
    | sp => decide
    | xzr => decide
  print_ok r := by
    cases r with
    | gpr i =>
      have := numeral_ok (b := 10) (by decide) (by decide) i.toNat
      refine tokenOk_of (by simp [printReg]) fun c hc => ?_
      simp only [printReg, List.mem_cons] at hc
      rcases hc with rfl | hc
      · decide
      · exact (this.2 c hc).1
    | sp => decide
    | xzr => decide

/-! ## The vendored instruction syntax -/

/-- The vendored instruction constructors `check`'s forms stand for. -/
inductive Mnemonic where
  | adr | addSubImm | logicalImm | moveWide | logicalShift | addSubShift | addSubExt | condSelect
  | b | bl | bCond | nop | cbz | tbz | ret | ldr | str | system
  deriving DecidableEq, Repr

def mnemonicName : Mnemonic → Bytes
  | .adr => ascii "adr"
  | .addSubImm => ascii "addSubImm"
  | .logicalImm => ascii "logicalImm"
  | .moveWide => ascii "moveWide"
  | .logicalShift => ascii "logicalShift"
  | .addSubShift => ascii "addSubShift"
  | .addSubExt => ascii "addSubExt"
  | .condSelect => ascii "condSelect"
  | .b => ascii "b"
  | .bl => ascii "bl"
  | .bCond => ascii "bCond"
  | .nop => ascii "nop"
  | .cbz => ascii "cbz"
  | .tbz => ascii "tbz"
  | .ret => ascii "ret"
  | .ldr => ascii "ldr"
  | .str => ascii "str"
  | .system => ascii "system"

instance : Field Mnemonic :=
  enumField mnemonicName
    [.adr, .addSubImm, .logicalImm, .moveWide, .logicalShift, .addSubShift, .addSubExt, .condSelect,
     .b, .bl, .bCond, .nop, .cbz, .tbz, .ret, .ldr, .str, .system]
    (by intro a; cases a <;> decide) (by intro a; cases a <;> decide)

/-- The token of the only addressing mode written: `Offset`. -/
def offsetMode : Bytes := ascii "Offset"

/-- **The syntax of a form**: the vendored instruction it stands for (`Form.toInstr`), written as
its constructor's name and its fields in order (`parseInstr_formSyntax`). -/
def formSyntax : Form → List Bytes
  | .adr p rd off => [tok Mnemonic.adr, tok p, tok rd.toReg, tok off]
  | .addSubImm w op rd rn imm sh =>
    [tok Mnemonic.addSubImm, tok w, tok op, tok rd.toReg, tok rn.toReg, tok imm, tok sh]
  | .spAdd imm sh => [tok Mnemonic.addSubImm, tok RegWidth.W64, tok AddSubOp.ADD, tok Reg.sp, tok Reg.sp,
      tok imm, tok sh]
  | .spSub imm sh => [tok Mnemonic.addSubImm, tok RegWidth.W64, tok AddSubOp.SUB, tok Reg.sp, tok Reg.sp,
      tok imm, tok sh]
  | .logicalImm w op rd rn mask => [tok Mnemonic.logicalImm, tok w, tok op, tok rd.toReg, tok rn.toReg, tok mask]
  | .moveWide w op rd imm hw => [tok Mnemonic.moveWide, tok w, tok op, tok rd.toReg, tok imm, tok hw]
  | .logicalShift w op rd rn rm st a =>
    [tok Mnemonic.logicalShift, tok w, tok op, tok rd.toReg, tok rn.toReg, tok rm.toReg, tok st, tok a]
  | .addSubShift w op rd rn rm st a =>
    [tok Mnemonic.addSubShift, tok w, tok op, tok rd.toReg, tok rn.toReg, tok rm.toReg, tok st, tok a]
  | .addSubExt w op rd rn rm e a =>
    [tok Mnemonic.addSubExt, tok w, tok op, tok rd.toReg, tok rn.toReg, tok rm.toReg, tok e, tok a]
  | .condSelect w op rd rn rm c =>
    [tok Mnemonic.condSelect, tok w, tok op, tok rd.toReg, tok rn.toReg, tok rm.toReg, tok c]
  | .b off => [tok Mnemonic.b, tok off]
  | .bl off => [tok Mnemonic.bl, tok off]
  | .bCond c off => [tok Mnemonic.bCond, tok c, tok off]
  | .nop => [tok Mnemonic.nop]
  | .cbz w nz rt off => [tok Mnemonic.cbz, tok w, tok nz, tok rt.toReg, tok off]
  | .tbz w nz rt bit off => [tok Mnemonic.tbz, tok w, tok nz, tok rt.toReg, tok bit, tok off]
  | .ret rn => [tok Mnemonic.ret, tok rn.toReg]
  | .ldr w sz sg rt base off =>
    [tok Mnemonic.ldr, tok w, tok sz, tok sg, tok rt.toReg, offsetMode, tok base.toReg, tok off]
  | .str sz rt base off => [tok Mnemonic.str, tok sz, tok rt.toReg, offsetMode, tok base.toReg, tok off]
  | .svc => [tok Mnemonic.system, tok false, tok (0#16)]

/-- The instruction the fields after a constructor's name give. -/
def parseArgs : Mnemonic → List Bytes → Option Instr
  | .adr, args => match args with
    | [p, rd, off] => return .adr (← Field.parse p) (← Field.parse rd) (← Field.parse off)
    | _ => none
  | .addSubImm, args => match args with
    | [w, op, rd, rn, imm, sh] =>
      return .addSubImm (← Field.parse w) (← Field.parse op) (← Field.parse rd) (← Field.parse rn)
        (← Field.parse imm) (← Field.parse sh)
    | _ => none
  | .logicalImm, args => match args with
    | [w, op, rd, rn, mask] =>
      return .logicalImm (← Field.parse w) (← Field.parse op) (← Field.parse rd) (← Field.parse rn)
        (← Field.parse mask)
    | _ => none
  | .moveWide, args => match args with
    | [w, op, rd, imm, hw] =>
      return .moveWide (← Field.parse w) (← Field.parse op) (← Field.parse rd) (← Field.parse imm)
        (← Field.parse hw)
    | _ => none
  | .logicalShift, args => match args with
    | [w, op, rd, rn, rm, st, a] =>
      return .logicalShift (← Field.parse w) (← Field.parse op) (← Field.parse rd) (← Field.parse rn)
        (← Field.parse rm) (← Field.parse st) (← Field.parse a)
    | _ => none
  | .addSubShift, args => match args with
    | [w, op, rd, rn, rm, st, a] =>
      return .addSubShift (← Field.parse w) (← Field.parse op) (← Field.parse rd) (← Field.parse rn)
        (← Field.parse rm) (← Field.parse st) (← Field.parse a)
    | _ => none
  | .addSubExt, args => match args with
    | [w, op, rd, rn, rm, e, a] =>
      return .addSubExt (← Field.parse w) (← Field.parse op) (← Field.parse rd) (← Field.parse rn)
        (← Field.parse rm) (← Field.parse e) (← Field.parse a)
    | _ => none
  | .condSelect, args => match args with
    | [w, op, rd, rn, rm, c] =>
      return .condSelect (← Field.parse w) (← Field.parse op) (← Field.parse rd) (← Field.parse rn)
        (← Field.parse rm) (← Field.parse c)
    | _ => none
  | .b, args => match args with
    | [off] => return .b (← Field.parse off)
    | _ => none
  | .bl, args => match args with
    | [off] => return .bl (← Field.parse off)
    | _ => none
  | .bCond, args => match args with
    | [c, off] => return .bCond (← Field.parse c) (← Field.parse off)
    | _ => none
  | .nop, args => match args with
    | [] => return .nop
    | _ => none
  | .cbz, args => match args with
    | [w, nz, rt, off] => return .cbz (← Field.parse w) (← Field.parse nz) (← Field.parse rt) (← Field.parse off)
    | _ => none
  | .tbz, args => match args with
    | [w, nz, rt, bit, off] =>
      return .tbz (← Field.parse w) (← Field.parse nz) (← Field.parse rt) (← Field.parse bit)
        (← Field.parse off)
    | _ => none
  | .ret, args => match args with
    | [rn] => return .ret (← Field.parse rn)
    | _ => none
  | .ldr, args => match args with
    | [w, sz, sg, rt, mode, base, off] =>
      if mode = offsetMode then
        return .ldr (← Field.parse w) (← Field.parse sz) (← Field.parse sg) (← Field.parse rt)
          (.Offset (← Field.parse base) (← Field.parse off))
      else none
    | _ => none
  | .str, args => match args with
    | [sz, rt, mode, base, off] =>
      if mode = offsetMode then
        return .str (← Field.parse sz) (← Field.parse rt) (.Offset (← Field.parse base) (← Field.parse off))
      else none
    | _ => none
  | .system, args => match args with
    | [h, imm] => return .system (← Field.parse h) (← Field.parse imm)
    | _ => none

/-- **The vendored instruction a row names**: its constructor's name, then its fields. -/
def parseInstr : List Bytes → Option Instr
  | [] => none
  | m :: args => (Field.parse m).bind (parseArgs · args)

/-- **A form's syntax names exactly the vendored instruction the form stands for.** -/
theorem parseInstr_formSyntax (f : Form) : parseInstr (formSyntax f) = some f.toInstr := by
  cases f
  all_goals first | (simp only [formSyntax, parseInstr, parseArgs, tok, Field.parse_print, Option.bind_some, Option.pure_def, Option.bind_eq_bind, ite_true]; rfl) | skip

theorem formSyntax_ok (f : Form) : ∀ t ∈ formSyntax f, tokenOk t = true := by
  intro t ht
  cases f <;> simp only [formSyntax, List.mem_cons, List.not_mem_nil, or_false] at ht <;>
    rcases ht with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl <;>
    first | exact Field.print_ok _ | decide

/-! ## The binding -/

/-- For an LLVM image reached by equivalence: the digests of the exact LCB image and of the bytes
of its certificate file. -/
structure Transfer where
  lcbImage : Digest .executable
  lcbCertificate : Digest .evidence
  deriving DecidableEq

/-- **What a certificate is about.** -/
structure Binding where
  image : Digest .executable
  target : Backend.LCB.Target
  profiles : List Nat
  backend : Interfaces.BackendKind
  inventory : Digest .inventory
  route : Interfaces.Route
  source : Digest .source
  path : List UInt8
  project : Driver.Project.ManifestIdentity
  transfer : Option Transfer
  deriving DecidableEq

/-- **A certificate file's contents**: the binding and the certificate. -/
structure File where
  binding : Binding
  certificate : Certificate
  deriving DecidableEq

instance (d : Evidence.DigestDomain) : Field (Digest d) where
  print x := hexBytes x.bytes.data.toList
  parse t := (parseHexBytes t).bind fun l =>
    if h : l.length = Evidence.digestWidth then some ⟨⟨l.toArray⟩, by simpa [ByteArray.size] using h⟩
    else none
  parse_print x := by
    obtain ⟨⟨arr⟩, size⟩ := x
    have : arr.toList.length = Evidence.digestWidth := by simpa [ByteArray.size] using size
    simp [parseHexBytes_hexBytes, this]
  print_ok x := by
    refine tokenOk_of ?_ (hexBytes_printable _)
    have size := x.size_eq
    intro h
    have : x.bytes.data.toList = [] := by
      cases hx : x.bytes.data.toList with
      | nil => rfl
      | cons b bs => simp [hexBytes, hx, hexByte] at h
    have : x.bytes.size = 0 := by simp [ByteArray.size, ← Array.length_toList, this]
    rw [this] at size
    exact absurd size (by decide)

def targetName : Backend.LCB.Target → Bytes
  | .x86_64Linux => ascii "x86_64-linux"
  | .aarch64Linux => ascii "aarch64-linux"
  | .aarch64Macos => ascii "aarch64-macos"

instance : Field Backend.LCB.Target :=
  enumField targetName [.x86_64Linux, .aarch64Linux, .aarch64Macos] (by intro a; cases a <;> decide)
    (by intro a; cases a <;> decide)

def backendKindName : Interfaces.BackendKind → Bytes
  | .llvm => ascii "llvm"
  | .lcb => ascii "lcb"

instance : Field Interfaces.BackendKind :=
  enumField backendKindName [.llvm, .lcb] (by intro a; cases a <;> decide) (by intro a; cases a <;> decide)

def routeName : Interfaces.Route → Bytes
  | .checked => ascii "checked"
  | .unchecked => ascii "unchecked"

instance : Field Interfaces.Route :=
  enumField routeName [.checked, .unchecked] (by intro a; cases a <;> decide) (by intro a; cases a <;> decide)

def endingBackendName : Arm64WriteAll.Backend → Bytes
  | .llvm => ascii "llvm"
  | .lcb => ascii "lcb"

instance : Field Arm64WriteAll.Backend :=
  enumField endingBackendName [.llvm, .lcb] (by intro a; cases a <;> decide) (by intro a; cases a <;> decide)

/-- `none`, or a digest. -/
def printOpt {d : Evidence.DigestDomain} : Option (Digest d) → Bytes
  | none => ascii "none"
  | some x => tok x

def parseOpt {d : Evidence.DigestDomain} (t : Bytes) : Option (Option (Digest d)) :=
  match (Field.parse t : Option (Digest d)) with
  | some x => some (some x)
  | none => if t = ascii "none" then some none else none

theorem parseOpt_printOpt {d : Evidence.DigestDomain} (x : Option (Digest d)) :
    parseOpt (printOpt x) = some x := by
  cases x with
  | none => rfl
  | some x => simp [parseOpt, printOpt, tok]

theorem printOpt_ok {d : Evidence.DigestDomain} (x : Option (Digest d)) : tokenOk (printOpt x) = true := by
  cases x with
  | none => rfl
  | some x => exact Field.print_ok x

/-- The project: `absent`, or its root manifest's digest. -/
def printProject : Driver.Project.ManifestIdentity → Bytes
  | .absent => ascii "absent"
  | .present x => tok x

def parseProject (t : Bytes) : Option Driver.Project.ManifestIdentity :=
  match (Field.parse t : Option (Digest .manifest)) with
  | some x => some (.present x)
  | none => if t = ascii "absent" then some .absent else none

theorem parseProject_printProject (p : Driver.Project.ManifestIdentity) :
    parseProject (printProject p) = some p := by
  cases p with
  | absent => rfl
  | present x => simp [parseProject, printProject, tok]

theorem printProject_ok (p : Driver.Project.ManifestIdentity) : tokenOk (printProject p) = true := by
  cases p with
  | absent => decide
  | present x => exact Field.print_ok x

/-- Bytes as one token: `-` when there are none, else in hexadecimal (the expected stderr bytes and
the source path's bytes). -/
def printHex : List UInt8 → Bytes
  | [] => ascii "-"
  | b :: bs => hexBytes (b :: bs)

def parseHex (t : Bytes) : Option (List UInt8) :=
  match parseHexBytes t with
  | some (b :: bs) => some (b :: bs)
  | _ => if t = ascii "-" then some [] else none

theorem parseHex_printHex (s : List UInt8) : parseHex (printHex s) = some s := by
  cases s with
  | nil => rfl
  | cons b bs => simp [parseHex, printHex, parseHexBytes_hexBytes]

theorem printHex_ok (s : List UInt8) : tokenOk (printHex s) = true := by
  cases s with
  | nil => decide
  | cons b bs => exact tokenOk_of (by simp [printHex, hexBytes, hexByte]) (hexBytes_printable _)

/-! ## The file -/

def kwVersion : Bytes := ascii "concrete-image-certificate"
def kwImage : Bytes := ascii "image"
def kwTarget : Bytes := ascii "target"
def kwProfiles : Bytes := ascii "profiles"
def kwBackend : Bytes := ascii "backend"
def kwInventory : Bytes := ascii "inventory"
def kwRoute : Bytes := ascii "route"
def kwSource : Bytes := ascii "source"
def kwSourcePath : Bytes := ascii "source-path"
def kwProject : Bytes := ascii "project"
def kwLcbImage : Bytes := ascii "lcb-image"
def kwLcbCertificate : Bytes := ascii "lcb-certificate"
def kwObservation : Bytes := ascii "observation"
def kwWindow : Bytes := ascii "window"
def kwBound : Bytes := ascii "bound"
def kwEnding : Bytes := ascii "ending"
def kwStop : Bytes := ascii "stop"
def kwWriteAll : Bytes := ascii "writeAll"
def kwRows : Bytes := ascii "rows"
def kwRow : Bytes := ascii "row"

/-- The format's version. Version 2 (2026-12-16): the `route` line is the compilation route; version 1
wrote `checked` there for every image. -/
def version : Nat := 2

/-- The line of a row: its index, its address in hexadecimal and its form's syntax. -/
def rowLine (i a : Nat) (f : Form) : List Bytes := kwRow :: tok i :: hexNat a :: formSyntax f

/-- The lines of the rows, the first with index `i`. -/
def rowLines : Nat → List (Nat × Form) → List (List Bytes)
  | _, [] => []
  | i, (a, f) :: rs => rowLine i a f :: rowLines (i + 1) rs

def endingLine : Ending → List Bytes
  | .stop => [kwEnding, kwStop]
  | .writeAll be code => [kwEnding, kwWriteAll, tok be, tok code]

/-- **The lines of a file**: the version, the binding, the certificate's fields and its rows. -/
def fileLines (f : File) : List (List Bytes) :=
  let b := f.binding
  let c := f.certificate
  [[kwVersion, tok version],
   [kwImage, tok b.image],
   [kwTarget, tok b.target],
   kwProfiles :: b.profiles.map tok,
   [kwBackend, tok b.backend],
   [kwInventory, tok b.inventory],
   [kwRoute, tok b.route],
   [kwSource, tok b.source],
   [kwSourcePath, printHex b.path],
   [kwProject, printProject b.project],
   [kwLcbImage, printOpt (b.transfer.map (·.lcbImage))],
   [kwLcbCertificate, printOpt (b.transfer.map (·.lcbCertificate))],
   [kwObservation, tok c.observation.status, printHex c.observation.stderr],
   [kwWindow, tok c.window],
   [kwBound, tok c.bound],
   endingLine c.ending,
   [kwRows, tok c.code.length]] ++ rowLines 0 c.code

/-- **The writer.** -/
def write (f : File) : Bytes := render (fileLines f)

/-- A binding field, named by a refusal. -/
inductive BindingField where
  | image | target | profiles | backend | inventory | route | source | path | project | lcbImage | lcbCertificate
  deriving DecidableEq, Repr

/-- **Why the reader or the verifier refuses.** Lines are numbered from 1. -/
inductive Refusal where
  /-- The text is not lines of tokens ended by newlines. -/
  | text
  /-- Fewer lines than the fields. -/
  | missing
  /-- A field's line is not its keyword and its value. -/
  | malformed (line : Nat)
  | version
  /-- The number of row lines is not the `rows` count. -/
  | count
  /-- The row at this position has another index. -/
  | order (row : Nat)
  | duplicate (address : Nat)
  /-- The row's instruction is not one of `check`'s forms. -/
  | form (row : Nat)
  /-- The text is not the writer's output of what it reads. -/
  | noncanonical
  | binding (field : BindingField)
  /-- An input is outside SHA-256's domain. -/
  | digest
  /-- The inventory lists the image's SHA-256 under neither backend's image name, or under both
  (`listedBackend`). -/
  | inventory
  /-- The image's code shows no one backend (`ImageBackend.imageBackend`). -/
  | backend
  /-- The inventory names a backend for the image other than the one its code shows. -/
  | mislabelled
  /-- The certificate's ending is at the `write_all` of a backend other than the one the image's
  code shows. -/
  | ending
  /-- A transfer is verified only by the equivalence proof milestone 3 part B supplies. -/
  | transfer
  /-- The image's bytes determine no certificate (`Arm64Check.certificateOf`). -/
  | uncertified
  /-- `check` refuses the image with the certificate. -/
  | check
  /-- The registered frontend reads no program from the source (`Certificate.frontend`). -/
  | source
  /-- The certificate's expected observation is not the source semantics' observation of the
  program (`ImageReplay.sourceReads`). -/
  | observation
  deriving DecidableEq, Repr

def BindingField.render : BindingField → String
  | .image => "image"
  | .target => "target"
  | .profiles => "profiles"
  | .backend => "backend"
  | .inventory => "inventory"
  | .route => "route"
  | .source => "source"
  | .path => "source-path"
  | .project => "project"
  | .lcbImage => "lcb-image"
  | .lcbCertificate => "lcb-certificate"

/-- A refusal as one line of text. -/
def Refusal.render : Refusal → String
  | .text => "not lines of tokens ended by newlines"
  | .missing => "missing fields"
  | .malformed line => s!"line {line} is not its field"
  | .version => "unsupported version"
  | .count => "the row lines are not the rows count"
  | .order row => s!"row {row} is out of order"
  | .duplicate address => s!"address {address} repeated"
  | .form row => s!"row {row} is not a checked instruction form"
  | .noncanonical => "not in canonical form"
  | .binding field => s!"bound to another {field.render}"
  | .digest => "an input is outside SHA-256's domain"
  | .inventory => "the inventory does not list the image under exactly one backend"
  | .backend => "the image's code is not exactly one backend's"
  | .mislabelled => "the inventory names another backend than the image's code shows"
  | .ending => "the certificate's ending names another backend than the image's code shows"
  | .transfer => "a transfer needs the equivalence proof (milestone 3 part B), which does not exist yet"
  | .uncertified => "the image's bytes determine no certificate"
  | .check => "the checker refuses the image with this certificate"
  | .source => "the registered frontend reads no program from the source"
  | .observation => "the certificate's observation is not the source's"

/-- A line of a keyword and one value. -/
def field {α : Type} [Field α] (n : Nat) (kw : Bytes) : List Bytes → Except Refusal α
  | [k, t] => if k = kw then (match Field.parse t with | some a => .ok a | none => .error (.malformed n))
      else .error (.malformed n)
  | _ => .error (.malformed n)

/-- A line of a keyword and a value read by `p`. -/
def fieldWith {α : Type} (p : Bytes → Option α) (n : Nat) (kw : Bytes) : List Bytes → Except Refusal α
  | [k, t] => if k = kw then (match p t with | some a => .ok a | none => .error (.malformed n))
      else .error (.malformed n)
  | _ => .error (.malformed n)

def profilesField : List Bytes → Except Refusal (List Nat)
  | k :: ts => if k = kwProfiles then (match ts.mapM Field.parse with
      | some ps => .ok ps
      | none => .error (.malformed 4)) else .error (.malformed 4)
  | [] => .error (.malformed 4)

def observationField : List Bytes → Except Refusal Arm64Refine.Expected
  | [k, s, e] => if k = kwObservation then (match Field.parse s, parseHex e with
      | some s, some e => .ok ⟨s, e⟩
      | _, _ => .error (.malformed 13)) else .error (.malformed 13)
  | _ => .error (.malformed 13)

def endingField : List Bytes → Except Refusal Ending
  | [k, s] => if k = kwEnding ∧ s = kwStop then .ok .stop else .error (.malformed 16)
  | [k, w, be, code] => if k = kwEnding ∧ w = kwWriteAll then (match Field.parse be, Field.parse code with
      | some be, some code => .ok (.writeAll be code)
      | _, _ => .error (.malformed 16)) else .error (.malformed 16)
  | _ => .error (.malformed 16)

/-- Both transfer digests or neither. -/
def transferOfFields : Option (Digest .executable) → Option (Digest .evidence) → Except Refusal (Option Transfer)
  | none, none => .ok none
  | some i, some c => .ok (some ⟨i, c⟩)
  | _, _ => .error (.malformed 12)

/-- The row at position `i`, with the addresses `seen` before it. -/
def parseRow (i : Nat) (seen : List Nat) : List Bytes → Except Refusal (Nat × Form)
  | k :: idx :: addr :: instr =>
    if k ≠ kwRow then .error (.malformed (18 + i)) else
    match (Field.parse idx : Option Nat), parseHexNat addr with
    | some j, some a =>
      if j ≠ i then .error (.order i)
      else if a ∈ seen then .error (.duplicate a)
      else match (parseInstr instr).bind classify with
        | some f => .ok (a, f)
        | none => .error (.form i)
    | _, _ => .error (.malformed (18 + i))
  | _ => .error (.malformed (18 + i))

/-- The rows from position `i`, with the addresses `seen` before them. -/
def parseRows : Nat → List Nat → List (List Bytes) → Except Refusal (List (Nat × Form))
  | _, _, [] => .ok []
  | i, seen, l :: ls =>
    match parseRow i seen l with
    | .error r => .error r
    | .ok (a, f) =>
      match parseRows (i + 1) (a :: seen) ls with
      | .error r => .error r
      | .ok rest => .ok ((a, f) :: rest)

/-- **The file the lines give**, field by field. -/
def parseLines : List (List Bytes) → Except Refusal File
  | lv :: li :: lt :: lp :: lb :: linv :: lr :: ls :: lsp :: lj :: lli :: llc :: lo :: lw :: lbd :: le :: lrows :: rows => do
    let v : Nat ← field 1 kwVersion lv
    if v ≠ version then throw .version
    let image ← field 2 kwImage li
    let target ← field 3 kwTarget lt
    let profiles ← profilesField lp
    let backend ← field 5 kwBackend lb
    let inventory ← field 6 kwInventory linv
    let route ← field 7 kwRoute lr
    let source ← field 8 kwSource ls
    let path ← fieldWith parseHex 9 kwSourcePath lsp
    let project ← fieldWith parseProject 10 kwProject lj
    let lcbImage ← fieldWith parseOpt 11 kwLcbImage lli
    let lcbCertificate ← fieldWith parseOpt 12 kwLcbCertificate llc
    let transfer ← transferOfFields lcbImage lcbCertificate
    let observation ← observationField lo
    let window ← field 14 kwWindow lw
    let bound ← field 15 kwBound lbd
    let ending ← endingField le
    let count : Nat ← field 17 kwRows lrows
    if rows.length ≠ count then throw .count
    let code ← parseRows 0 [] rows
    pure ⟨⟨image, target, profiles, backend, inventory, route, source, path, project, transfer⟩,
      ⟨observation, window, bound, code, ending⟩⟩
  | _ => throw .missing

/-- **The reader**: the file the text's lines give, if the text is exactly the writer's output of
that file. -/
def parse (text : Bytes) : Except Refusal File :=
  match lines text with
  | none => .error .text
  | some ls =>
    match parseLines ls with
    | .error r => .error r
    | .ok f => if write f = text then .ok f else .error .noncanonical

/-- The first field in which two bindings differ. -/
def mismatch (e b : Binding) : Option BindingField :=
  if e.image ≠ b.image then some .image
  else if e.target ≠ b.target then some .target
  else if e.profiles ≠ b.profiles then some .profiles
  else if e.backend ≠ b.backend then some .backend
  else if e.inventory ≠ b.inventory then some .inventory
  else if e.route ≠ b.route then some .route
  else if e.source ≠ b.source then some .source
  else if e.path ≠ b.path then some .path
  else if e.project ≠ b.project then some .project
  else if e.transfer.map (·.lcbImage) ≠ b.transfer.map (·.lcbImage) then some .lcbImage
  else if e.transfer.map (·.lcbCertificate) ≠ b.transfer.map (·.lcbCertificate) then some .lcbCertificate
  else none

/-- **The reader against an expected binding**: the certificate of the file the text gives, if its
binding is `expected`. -/
def read (expected : Binding) (text : Bytes) : Except Refusal Certificate :=
  match parse text with
  | .error r => .error r
  | .ok f =>
    match mismatch expected f.binding with
    | some field => .error (.binding field)
    | none => .ok f.certificate

/-! ## The verifier and the writer of the driver -/

/-- The image's digest, in the `executable` domain, of its bytes (`Arm64Claim.bytesOf`, the bytes
`check` reads). -/
def imageDigest (image : LEBytes) : Option (Digest .executable) :=
  Digest.shaList .executable (Arm64Claim.bytesOf image).data.toList

/-! ### The publication's inventory -/

/-- The SHA-256 the publication's `sha256sum` inventory lists for an image: of its bytes
(`Arm64Claim.bytesOf`), raw, with no domain separation (`Native.Trace.inventory`). -/
def listedDigest (image : LEBytes) : Option ByteArray :=
  (Artifact.Sha256.hashList (Arm64Claim.bytesOf image).data.toList).map fun l => ⟨l.toArray⟩

/-- The name the publication gives a backend's image (`Native.Build`'s `<backend>.exe`). -/
def imageName : Interfaces.BackendKind → String
  | .llvm => "llvm.exe"
  | .lcb => "lcb.exe"

/-- The inventory's line for an image with SHA-256 `digest` under a backend's image name
(`NativePolicy.inventoryLine`, the renderer of `Native.Trace.inventory`), as bytes. -/
def inventoryLineOf (digest : ByteArray) (backend : Interfaces.BackendKind) : Bytes :=
  (NativePolicy.inventoryLine (NativePolicy.digestHex digest) (imageName backend)).toUTF8.data.toList

/-- **An inventory lists a line** (ended by its newline): the line follows the inventory's start or
a newline of it. -/
def Lists (inventory line : Bytes) : Prop := (10 :: line) <:+: (10 :: inventory)

instance (inventory line : Bytes) : Decidable (Lists inventory line) :=
  inferInstanceAs (Decidable ((10 :: line) <:+: (10 :: inventory)))

/-- **The backend an inventory names for an image**: the one backend whose image name the
inventory lists with the image's SHA-256 (`inventoryLineOf`); none if it lists the image under
neither name or under both. -/
def listedBackend (image : LEBytes) (inventory : Bytes) : Option Interfaces.BackendKind := do
  let d ← listedDigest image
  match decide (Lists inventory (inventoryLineOf d .llvm)), decide (Lists inventory (inventoryLineOf d .lcb)) with
  | true, false => some .llvm
  | false, true => some .lcb
  | _, _ => none

/-! ### The binding -/

/-- What the verifier is told about an image: the compilation route, the loaded source (its bytes,
path and project table, `Stages.Input`), the project's manifest identity, and the bytes of the
publication's `sha256sum` inventory of the image's build (`<backend>.link.sha256`). Not the backend,
which the verifier derives (`bindingOf`). -/
structure Claim where
  route : Interfaces.Route
  input : Stages.Input
  project : Driver.Project.ManifestIdentity
  inventory : Bytes

/-- The page sizes of the profiles `check` runs under. -/
def checkedProfiles : List Nat := Elf64.arm64Profiles.map (·.pageSize)

/-- **The binding the inputs determine**: the image's digest, aarch64-linux, the checked profiles,
the backend the image's code shows (`imageBackend`; `.backend` if none), which must be the one the
inventory names for the image (`listedBackend`; `.inventory` if none, `.mislabelled` if another), the
inventory's digest, the claim's route, the
digest of the source's bytes, the bytes of its path, the project's identity, and no transfer;
`.digest` if an input is outside SHA-256's domain. -/
def bindingOf (image : LEBytes) (c : Claim) : Except Refusal Binding :=
  match imageDigest image, Digest.shaList .inventory c.inventory, Digest.shaList .source c.input.source.data.toList with
  | some d, some inv, some s =>
    match imageBackend image, listedBackend image c.inventory with
    | none, _ => .error .backend
    | some _, none => .error .inventory
    | some backend, some listed =>
      if listed = backend then
        .ok ⟨d, .aarch64Linux, checkedProfiles, backend, inv, c.route, s,
          c.input.path.toUTF8.data.toList, c.project, none⟩
      else .error .mislabelled
  | _, _, _ => .error .digest

/-- The ending's `write_all`, if it has one, is `backend`'s. -/
def endingAgrees (backend : Interfaces.BackendKind) : Ending → Bool
  | .stop => true
  | .writeAll be _ => decide (kindOf be = backend)

/-- **The checks of a certificate read for an image whose code shows `backend`**: its ending is
`backend`'s (`endingAgrees`), `check` accepts the image with it, the
registered frontend reads a program from the source (`Certificate.frontend`), and the certificate's
expected observation reads as the source semantics' observation of that program
(`ImageReplay.sourceReads`), the source observation the image replay (`ImageReplay.claimChecks`)
also requires. -/
def certificateChecks (image : LEBytes) (backend : Interfaces.BackendKind) (input : Stages.Input)
    (cert : Certificate) : Except Refusal Unit :=
  if !endingAgrees backend cert.ending then .error .ending
  else if check image cert then
    match Certificate.frontend input with
    | none => .error .source
    | some program => if ImageReplay.sourceReads input program cert then .ok () else .error .observation
  else .error .check

/-- Read the certificate under the binding the inputs determine, and run `certificateChecks` on it. -/
def verifyWith (image : LEBytes) (c : Claim) (text : Bytes) : Except Refusal Certificate :=
  match bindingOf image c with
  | .error r => .error r
  | .ok b =>
    match read b text with
    | .error r => .error r
    | .ok cert =>
      match certificateChecks image b.backend c.input cert with
      | .error r => .error r
      | .ok () => .ok cert

/-- **The verifier.** Without a transfer: `verifyWith`. A transfer (`lcb`: an LCB image and its
certificate file's bytes, for an LLVM image reached by equivalence) is refused (`.transfer`): the
format records one, but only the equivalence proof of milestone 3 part B can verify it. -/
def verify (image : LEBytes) (c : Claim) (lcb : Option (LEBytes × Bytes)) (text : Bytes) :
    Except Refusal Certificate :=
  match lcb with
  | none => verifyWith image c text
  | some _ => .error .transfer

/-- **The driver's writer**: the certificate the image's bytes determine (`certificateOf`), written
under the binding the inputs determine, if `certificateChecks` accepts it; otherwise the reason. -/
def issue (image : LEBytes) (c : Claim) : Except Refusal Bytes :=
  match Arm64Check.certificateOf image with
  | none => .error .uncertified
  | some cert =>
    match bindingOf image c with
    | .error r => .error r
    | .ok b =>
      match certificateChecks image b.backend c.input cert with
      | .error r => .error r
      | .ok () => .ok (write ⟨b, cert⟩)

/-! ## The round trip -/

section RoundTrip

theorem field_tok {α : Type} [Field α] (n : Nat) (kw : Bytes) (a : α) : field n kw [kw, tok a] = .ok a := by
  simp [field, tok]

theorem fieldWith_of {α : Type} {p : Bytes → Option α} {t : Bytes} {a : α} (h : p t = some a) (n : Nat)
    (kw : Bytes) : fieldWith p n kw [kw, t] = .ok a := by
  simp [fieldWith, h]

theorem mapM_parse_comp {α : Type} [Field α] : ∀ l : List α, l.mapM (Field.parse ∘ (tok : α → Bytes)) = some l
  | [] => rfl
  | a :: l => by simp [tok, mapM_parse_comp l]

theorem rowLines_length : ∀ (i : Nat) (rs : List (Nat × Form)), (rowLines i rs).length = rs.length
  | _, [] => rfl
  | i, (_, _) :: rs => by simp [rowLines, rowLines_length (i + 1) rs]

theorem parseRows_rowLines : ∀ (rs : List (Nat × Form)) (i : Nat) (seen : List Nat),
    (rs.map Prod.fst).Nodup → (∀ a ∈ rs.map Prod.fst, a ∉ seen) → parseRows i seen (rowLines i rs) = .ok rs
  | [], _, _, _, _ => rfl
  | (a, f) :: rs, i, seen, nd, fresh => by
    simp only [List.map_cons, List.nodup_cons] at nd
    have ha : a ∉ seen := fresh a (List.mem_cons_self ..)
    have rest := parseRows_rowLines rs (i + 1) (a :: seen) nd.2 fun x hx hs => by
      rcases List.mem_cons.mp hs with rfl | hs
      · exact nd.1 hx
      · exact fresh x (List.mem_cons_of_mem _ hx) hs
    have row : parseRow i seen (rowLine i a f) = .ok (a, f) := by
      simp [parseRow, rowLine, tok, parseHexNat_hexNat, ha, parseInstr_formSyntax, classify_toInstr]
    simp [rowLines, parseRows, row, rest]

theorem transferOfFields_map (t : Option Transfer) :
    transferOfFields (t.map (·.lcbImage)) (t.map (·.lcbCertificate)) = .ok t := by
  cases t <;> rfl

theorem endingField_endingLine (e : Ending) : endingField (endingLine e) = .ok e := by
  cases e <;> simp [endingField, endingLine, tok]

theorem observationField_of (o : Arm64Refine.Expected) :
    observationField [kwObservation, tok o.status, printHex o.stderr] = .ok o := by
  simp [observationField, tok, parseHex_printHex]

/-- **Reading the lines of a file gives the file**, for every file whose rows have distinct
addresses. -/
theorem parseLines_fileLines (f : File) (nd : (f.certificate.code.map Prod.fst).Nodup) :
    parseLines (fileLines f) = .ok f := by
  obtain ⟨⟨image, target, profiles, backend, inventory, route, source, path, project, transfer⟩,
    ⟨observation, window, bound, code, ending⟩⟩ := f
  simp only at nd
  simp only [fileLines, List.cons_append, List.nil_append, parseLines, field_tok,
    fieldWith_of (parseHex_printHex _), fieldWith_of (parseProject_printProject _),
    fieldWith_of (parseOpt_printOpt _),
    transferOfFields_map, observationField_of, endingField_endingLine, rowLines_length,
    parseRows_rowLines code 0 [] nd (fun _ _ h => nomatch h), bind, Except.bind, pure, Except.pure,
    version, ne_eq, not_true_eq_false, ite_false, throw, throwThe, MonadExceptOf.throw]
  simp [profilesField, mapM_parse_comp]

theorem rowLines_ok : ∀ (i : Nat) (rs : List (Nat × Form)), LinesOk (rowLines i rs)
  | _, [] => fun _ h => nomatch h
  | i, (a, f) :: rs => by
    intro l hl
    rcases List.mem_cons.mp hl with rfl | hl
    · refine ⟨by simp [rowLine], fun t ht => ?_⟩
      simp only [rowLine, List.mem_cons] at ht
      rcases ht with rfl | rfl | rfl | ht
      · decide
      · exact Field.print_ok _
      · exact hexNat_ok _
      · exact formSyntax_ok f t ht
    · exact rowLines_ok (i + 1) rs l hl

theorem endingLine_ok (e : Ending) : endingLine e ≠ [] ∧ ∀ t ∈ endingLine e, tokenOk t = true := by
  cases e <;> refine ⟨by simp [endingLine], ?_⟩ <;> simp only [endingLine, List.forall_mem_cons] <;>
    simp [tok, Field.print_ok] <;> decide

theorem keywords_ok : tokenOk kwVersion = true ∧ tokenOk kwImage = true ∧ tokenOk kwTarget = true ∧
    tokenOk kwProfiles = true ∧ tokenOk kwBackend = true ∧ tokenOk kwInventory = true ∧ tokenOk kwRoute = true ∧
    tokenOk kwSource = true ∧ tokenOk kwSourcePath = true ∧ tokenOk kwProject = true ∧ tokenOk kwLcbImage = true ∧
    tokenOk kwLcbCertificate = true ∧ tokenOk kwObservation = true ∧ tokenOk kwWindow = true ∧
    tokenOk kwBound = true ∧ tokenOk kwRows = true := by decide

/-- Every line of a file is nonempty and made of tokens. -/
theorem fileLines_ok (f : File) : LinesOk (fileLines f) := by
  intro l hl
  simp only [fileLines, List.cons_append, List.nil_append, List.mem_cons] at hl
  rcases hl with rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | rfl | hl
  all_goals first
    | exact rowLines_ok 0 _ l hl
    | exact endingLine_ok _
    | exact ⟨by simp, by simp [keywords_ok, tok, Field.print_ok, printProject_ok, printOpt_ok, printHex_ok]⟩

/-- **The round trip**: for every file whose rows have distinct addresses, reading the writer's
output gives the file. -/
theorem parse_write (f : File) (nd : (f.certificate.code.map Prod.fst).Nodup) : parse (write f) = .ok f := by
  simp [parse, write, lines_render (fileLines_ok f), parseLines_fileLines f nd]

/-- **The reader is canonical**: every text it reads is the writer's output of what it reads. -/
theorem write_parse {text : Bytes} {f : File} (h : parse text = .ok f) : write f = text := by
  unfold parse at h
  split at h
  · cases h
  · split at h
    · cases h
    · split at h
      · cases h; assumption
      · cases h

/-- A row's address is not one met before. -/
theorem parseRow_fresh {i : Nat} {seen : List Nat} {l : List Bytes} {a : Nat} {f : Form}
    (h : parseRow i seen l = .ok (a, f)) : a ∉ seen := by
  unfold parseRow at h
  split at h
  · split at h
    · cases h
    · split at h
      · split at h
        · cases h
        · split at h
          · cases h
          · split at h
            · cases h; assumption
            · cases h
      · cases h
  · cases h

/-- The rows read from position `i` have distinct addresses, none of them in `seen`. -/
theorem parseRows_nodup : ∀ (ls : List (List Bytes)) (i : Nat) (seen : List Nat) (rs : List (Nat × Form)),
    parseRows i seen ls = .ok rs → (rs.map Prod.fst).Nodup ∧ ∀ a ∈ rs.map Prod.fst, a ∉ seen
  | [], _, _, rs, h => by cases h; simp
  | l :: ls, i, seen, rs, h => by
    unfold parseRows at h
    split at h
    · cases h
    · rename_i a f hrow
      split at h
      · cases h
      · rename_i rest hrest
        cases h
        have fresh := parseRow_fresh hrow
        obtain ⟨nd, out⟩ := parseRows_nodup ls (i + 1) (a :: seen) rest hrest
        refine ⟨?_, ?_⟩
        · simp only [List.map_cons, List.nodup_cons]
          exact ⟨fun hm => out a hm (List.mem_cons_self ..), nd⟩
        · intro x hx hs
          simp only [List.map_cons, List.mem_cons] at hx
          rcases hx with rfl | hx
          · exact fresh hs
          · exact out x hx (List.mem_cons_of_mem _ hs)

/-- The rows of every file the lines give have distinct addresses. -/
theorem parseLines_nodup {ls : List (List Bytes)} {f : File} (h : parseLines ls = .ok f) :
    (f.certificate.code.map Prod.fst).Nodup := by
  unfold parseLines at h
  split at h
  · rename_i rows
    simp only [bind, Except.bind, pure, Except.pure, throw, throwThe, MonadExceptOf.throw] at h
    repeat' (split at h <;> try (cases h; done))
    cases h
    exact (parseRows_nodup _ 0 [] _ ‹_›).1
  · cases h

/-- **Every file the reader returns has distinct addresses.** -/
theorem parse_nodup {text : Bytes} {f : File} (h : parse text = .ok f) :
    (f.certificate.code.map Prod.fst).Nodup := by
  unfold parse at h
  split at h
  · cases h
  · split at h
    · cases h
    · rename_i f' hf
      split at h
      · cases h; exact parseLines_nodup hf
      · cases h

/-- **The reader and the writer are inverse bijections** between the texts the reader accepts and
the files whose rows have distinct addresses: the reader accepts `text` with `f` exactly when `f`'s
rows have distinct addresses and `text` is the writer's output of `f`. -/
theorem parse_iff {text : Bytes} {f : File} :
    parse text = .ok f ↔ (f.certificate.code.map Prod.fst).Nodup ∧ write f = text :=
  ⟨fun h => ⟨parse_nodup h, write_parse h⟩, fun ⟨nd, w⟩ => w ▸ parse_write f nd⟩

theorem mismatch_self (b : Binding) : mismatch b b = none := by simp [mismatch]

theorem transfer_eq {x y : Option Transfer} (hi : x.map (·.lcbImage) = y.map (·.lcbImage))
    (hc : x.map (·.lcbCertificate) = y.map (·.lcbCertificate)) : x = y := by
  rcases x with _ | ⟨i, c⟩ <;> rcases y with _ | ⟨i', c'⟩ <;> simp_all

theorem mismatch_none {e b : Binding} (h : mismatch e b = none) : e = b := by
  unfold mismatch at h
  have step : ∀ {p : Prop} [Decidable p] {f : BindingField} {r : Option BindingField},
      (if p then some f else r) = none → ¬p ∧ r = none := by
    intro p _ f r h
    by_cases hp : p
    · simp [hp] at h
    · simp only [hp, ite_false] at h
      exact ⟨hp, h⟩
  obtain ⟨h1, h⟩ := step h
  obtain ⟨h2, h⟩ := step h
  obtain ⟨h3, h⟩ := step h
  obtain ⟨h4, h⟩ := step h
  obtain ⟨h5, h⟩ := step h
  obtain ⟨h6, h⟩ := step h
  obtain ⟨h7, h⟩ := step h
  obtain ⟨h8, h⟩ := step h
  obtain ⟨h9, h⟩ := step h
  obtain ⟨h10, h⟩ := step h
  obtain ⟨h11, -⟩ := step h
  simp only [ne_eq, Decidable.not_not] at h1 h2 h3 h4 h5 h6 h7 h8 h9 h10 h11
  have ht := transfer_eq h10 h11
  cases e; cases b
  simp only at h1 h2 h3 h4 h5 h6 h7 h8 h9 ht
  subst h1 h2 h3 h4 h5 h6 h7 h8 h9 ht
  rfl

/-- **What the reader accepts** under an expected binding is exactly the writer's output of that
binding and the certificate it returns. -/
theorem read_sound {expected : Binding} {text : Bytes} {cert : Certificate}
    (h : read expected text = .ok cert) : write ⟨expected, cert⟩ = text := by
  unfold read at h
  split at h
  · cases h
  · rename_i f hf
    split at h
    · cases h
    · rename_i hm
      cases h
      rw [← write_parse hf, mismatch_none hm]

/-- The reader gives back every certificate whose rows have distinct addresses, under its binding. -/
theorem read_write (b : Binding) {cert : Certificate} (nd : (cert.code.map Prod.fst).Nodup) :
    read b (write ⟨b, cert⟩) = .ok cert := by
  simp [read, parse_write ⟨b, cert⟩ nd, mismatch_self]

end RoundTrip

/-- **The reader gives back every certificate `check` accepts**, under its binding: `check`
accepts only distinct addresses (`Arm64Check.check_nodup`). -/
theorem read_write_of_check (b : Binding) {bytes : LEBytes} {cert : Certificate} (ok : check bytes cert = true) :
    read b (write ⟨b, cert⟩) = .ok cert :=
  read_write b (Arm64Check.check_nodup ok)

/-! ## The verifier -/

section Verify

open Concrete.Certificate (frontend sourceObservation SourceProgram)

/-- **The backend an inventory names for an image** is listed with the image's SHA-256, and is
the only backend so listed. -/
theorem listedBackend_sound {image : LEBytes} {inventory : Bytes} {backend : Interfaces.BackendKind}
    (h : listedBackend image inventory = some backend) :
    ∃ d, listedDigest image = some d ∧ Lists inventory (inventoryLineOf d backend) ∧
      ∀ other, Lists inventory (inventoryLineOf d other) → other = backend := by
  unfold listedBackend at h
  cases hd : listedDigest image with
  | none => simp [hd] at h
  | some d =>
    simp only [hd, Option.bind_eq_bind, Option.bind_some] at h
    refine ⟨d, rfl, ?_⟩
    split at h <;> rename_i hl hc <;> cases h
    · refine ⟨of_decide_eq_true hl, fun other ho => ?_⟩
      cases other
      · rfl
      · exact absurd (decide_eq_true ho) (by simp [hc])
    · refine ⟨of_decide_eq_true hc, fun other ho => ?_⟩
      cases other
      · exact absurd (decide_eq_true ho) (by simp [hl])
      · rfl

/-- **The binding the inputs determine** has the claim's route, the inventory's digest and the
backend the image's code shows, which is the one the inventory names for the image. -/
theorem bindingOf_ok {image : LEBytes} {c : Claim} {b : Binding} (h : bindingOf image c = .ok b) :
    b.route = c.route ∧ Digest.shaList .inventory c.inventory = some b.inventory ∧
      imageBackend image = some b.backend ∧ listedBackend image c.inventory = some b.backend := by
  unfold bindingOf at h
  split at h
  · rename_i hi hv hs
    split at h
    · cases h
    · cases h
    · rename_i hb hl
      split at h
      · rename_i same
        cases h
        exact ⟨rfl, hv, hb, same ▸ hl⟩
      · cases h
  · cases h

/-- `bindingOf` on inputs whose digests are given, for a backend both the image's code and the inventory
show. -/
theorem bindingOf_ok_of {image : LEBytes} {route : Interfaces.Route} {input : Stages.Input}
    {project : Driver.Project.ManifestIdentity}
    {inventory : Bytes} {backend : Interfaces.BackendKind}
    {i : Digest .executable} {v : Digest .inventory} {s : Digest .source}
    (hi : imageDigest image = some i) (hv : Digest.shaList .inventory inventory = some v)
    (hs : Digest.shaList .source input.source.data.toList = some s)
    (shown : imageBackend image = some backend) (named : listedBackend image inventory = some backend) :
    bindingOf image ⟨route, input, project, inventory⟩ = .ok ⟨i, .aarch64Linux, checkedProfiles, backend, v, route, s,
      input.path.toUTF8.data.toList, project, none⟩ := by
  delta bindingOf; simp [hi, hv, hs, shown, named]

/-- The binding's project is the claim's, and its source digest the claimed source's. -/
theorem bindingOf_project {image : LEBytes} {c : Claim} {b : Binding} (h : bindingOf image c = .ok b) :
    b.project = c.project ∧ Digest.shaList .source c.input.source.data.toList = some b.source := by
  unfold bindingOf at h
  split at h
  · next hs =>
    split at h
    · cases h
    · cases h
    · split at h <;> cases h
      exact ⟨rfl, hs⟩
  · cases h

/-- What `endingAgrees` says of a `writeAll` ending. -/
theorem endingAgrees_sound {backend : Interfaces.BackendKind} {ending : Ending}
    (h : endingAgrees backend ending = true) :
    ∀ be code, ending = .writeAll be code → kindOf be = backend := by
  rintro be code rfl
  exact of_decide_eq_true h

/-- **What `certificateChecks` accepts**: the ending's `write_all`, if any, is `backend`'s,
`check` accepts the image with the certificate, and the certificate's expected observation reads as the observation the source semantics makes of the
program the registered frontend reads from the source. -/
theorem certificateChecks_sound {image : LEBytes} {backend : Interfaces.BackendKind}
    {input : Stages.Input} {cert : Certificate} (h : certificateChecks image backend input cert = .ok ()) :
    endingAgrees backend cert.ending = true ∧ check image cert = true ∧
      ∃ program o, frontend input = some program ∧ SourceProgram input program ∧
      sourceObservation input.project program = some o ∧
      ConcreteSpec.Slice0Source.Execution.observes (input.project, program) o ∧
      Arm64Process.Reads cert.observation.status cert.observation.stderr o := by
  unfold certificateChecks at h
  split at h
  · cases h
  · rename_i agrees
    split at h
    · rename_i ok
      split at h
      · cases h
      · rename_i program read
        split at h
        · rename_i reads
          obtain ⟨o, hobs, obs, hr⟩ := ImageReplay.sourceReads_sound reads
          exact ⟨by simpa using agrees, ok, program, o, read, Certificate.sourceProgram_of_frontend read,
            hobs, obs, hr⟩
        · cases h
    · cases h

/-- `certificateChecks` on an image `check` accepts with a certificate whose ending is `backend`'s,
and a source the frontend reads: whether the certificate's observation is the source's. -/
theorem certificateChecks_eq {image : LEBytes} {backend : Interfaces.BackendKind} {input : Stages.Input}
    {cert : Certificate} {program : ConcreteSpec.Surface0.Program}
    (agrees : endingAgrees backend cert.ending = true) (ok : check image cert = true)
    (read : frontend input = some program) :
    certificateChecks image backend input cert =
      if ImageReplay.sourceReads input program cert then .ok () else .error .observation := by
  simp [certificateChecks, agrees, ok, read]

/-- **What `verifyWith` accepts**: a certificate `certificateChecks` accepts, read from exactly the
writer's output of it under the binding the inputs determine. -/
theorem verifyWith_sound {image : LEBytes} {c : Claim} {text : Bytes} {cert : Certificate}
    (h : verifyWith image c text = .ok cert) :
    ∃ b, bindingOf image c = .ok b ∧ certificateChecks image b.backend c.input cert = .ok () ∧
      write ⟨b, cert⟩ = text := by
  unfold verifyWith at h
  split at h
  · cases h
  · rename_i b hb
    split at h
    · cases h
    · rename_i cert' hr
      split at h
      · cases h
      · rename_i hc
        cases h
        exact ⟨b, hb, hc, read_sound hr⟩

/-- **What the verifier accepts.** No transfer; a certificate `check` accepts on the image, read
from exactly the writer's output of it under the binding the inputs determine (`bindingOf`), whose
route is the claim's and whose backend is the one the image's code shows (`imageBackend`): the
inventory lists the image's SHA-256 under that backend's image name and under no other (`Lists`,
`inventoryLineOf`), the binding records the inventory's digest, and a `writeAll` ending is at that
backend's `write_all`; and the certificate's expected
observation reads as the observation `o` the source semantics makes of the program the registered
frontend reads from the source (`SourceProgram`), the reference observation of the bound source
(`Arm64Process.Reads.unique`: it reads as no other observation). -/
theorem verify_sound {image : LEBytes} {c : Claim} {lcb : Option (LEBytes × Bytes)} {text : Bytes}
    {cert : Certificate} (h : verify image c lcb text = .ok cert) :
    lcb = none ∧ check image cert = true ∧
      (∃ b, bindingOf image c = .ok b ∧ write ⟨b, cert⟩ = text ∧ b.route = c.route ∧
        Digest.shaList .inventory c.inventory = some b.inventory ∧ imageBackend image = some b.backend ∧
        (∀ be code, cert.ending = .writeAll be code → kindOf be = b.backend) ∧
        ∃ d, listedDigest image = some d ∧ Lists c.inventory (inventoryLineOf d b.backend) ∧
          ∀ other, Lists c.inventory (inventoryLineOf d other) → other = b.backend) ∧
      ∃ program o, SourceProgram c.input program ∧ sourceObservation c.input.project program = some o ∧
        ConcreteSpec.Slice0Source.Execution.observes (c.input.project, program) o ∧
        Arm64Process.Reads cert.observation.status cert.observation.stderr o := by
  rcases lcb with _ | l
  · obtain ⟨b, hb, hc, hw⟩ := verifyWith_sound h
    obtain ⟨agrees, ok, program, o, -, source, hobs, obs, hr⟩ := certificateChecks_sound hc
    obtain ⟨route, inv, shown, listed⟩ := bindingOf_ok hb
    obtain ⟨d, hd, yes, only⟩ := listedBackend_sound listed
    exact ⟨rfl, ok, ⟨b, hb, hw, route, inv, shown, endingAgrees_sound agrees, d, hd, yes, only⟩,
      program, o, source, hobs, obs, hr⟩
  · cases h

/-- **Every backend label of what the verifier accepts is the one the image's code shows**, for all
inputs: the `backend` line of the file the text gives, the backend the inventory names for the
image, and the backend of the certificate's ending if it is a `writeAll`. So `verify` refuses a
certificate or an inventory labelled otherwise. -/
theorem verify_backend {image : LEBytes} {c : Claim} {lcb : Option (LEBytes × Bytes)} {text : Bytes}
    {cert : Certificate} (h : verify image c lcb text = .ok cert) :
    ∃ f, parse text = .ok f ∧ f.certificate = cert ∧ imageBackend image = some f.binding.backend ∧
      listedBackend image c.inventory = some f.binding.backend ∧
      ∀ be code, cert.ending = .writeAll be code → kindOf be = f.binding.backend := by
  rcases lcb with _ | l
  · obtain ⟨b, hb, hc, hw⟩ := verifyWith_sound h
    obtain ⟨agrees, ok, -⟩ := certificateChecks_sound hc
    obtain ⟨-, -, shown, listed⟩ := bindingOf_ok hb
    exact ⟨⟨b, cert⟩, hw ▸ parse_write ⟨b, cert⟩ (Arm64Check.check_nodup ok), rfl, shown, listed,
      endingAgrees_sound agrees⟩
  · cases h

/-- The verifier on the writer's output of a certificate `check` accepts, under the binding the
inputs determine: the verdict of `certificateChecks`. -/
theorem verify_write {image : LEBytes} {c : Claim} {b : Binding} {cert : Certificate}
    (hb : bindingOf image c = .ok b) (ok : check image cert = true) :
    verify image c none (write ⟨b, cert⟩) = (certificateChecks image b.backend c.input cert).map fun () => cert := by
  simp only [verify, verifyWith, hb, read_write_of_check b ok]
  cases certificateChecks image b.backend c.input cert <;> rfl

/-- The driver's writer on an image whose bytes determine a certificate, under the binding the
inputs determine: the writer's output of it if `certificateChecks` accepts it, else the reason. -/
theorem issue_eq {image : LEBytes} {c : Claim} {b : Binding} {cert : Certificate}
    (derived : Arm64Check.certificateOf image = some cert) (hb : bindingOf image c = .ok b) :
    issue image c = (certificateChecks image b.backend c.input cert).map fun () => write ⟨b, cert⟩ := by
  unfold issue
  rw [derived, hb]
  dsimp only
  split <;> rename_i h <;> simp [h, Except.map]

/-- **The verifier refuses every transfer** until milestone 3 part B supplies the equivalence
proof. -/
theorem verify_transfer (image : LEBytes) (c : Claim) (l : LEBytes × Bytes) (text : Bytes) :
    verify image c (some l) text = .error .transfer := rfl

/-- **The verifier accepts what the driver's writer issues**: the certificate the image's bytes
determine. -/
theorem verify_issue {image : LEBytes} {c : Claim} {text : Bytes} (h : issue image c = .ok text) :
    ∃ cert, Arm64Check.certificateOf image = some cert ∧ verify image c none text = .ok cert := by
  cases hcert : Arm64Check.certificateOf image with
  | none => simp [issue, hcert] at h
  | some cert =>
    cases hb : bindingOf image c with
    | error r => simp [issue, hcert, hb] at h
    | ok b =>
      rw [issue_eq hcert hb] at h
      cases hc : certificateChecks image b.backend c.input cert with
      | error r => rw [hc] at h; cases h
      | ok u =>
        rw [hc] at h
        cases h
        obtain ⟨-, ok, -⟩ := certificateChecks_sound hc
        exact ⟨cert, rfl, by rw [verify_write hb ok, hc]; rfl⟩

/-- **A text the verifier accepts with the certificate the image's bytes determine is the writer's**:
`verify` alone accepts other certificates too, for instance with a larger bound or window. -/
theorem issue_of_verify {image : LEBytes} {c : Claim} {text : Bytes} {cert : Certificate}
    (derived : Arm64Check.certificateOf image = some cert) (h : verify image c none text = .ok cert) :
    issue image c = .ok text := by
  obtain ⟨b, hb, hc, hw⟩ := verifyWith_sound h
  rw [issue_eq derived hb, hc, ← hw]
  rfl

/-- The bytes of an image read from a file are the file's bytes. -/
theorem bytesOf_ofByteArray (file : ByteArray) : Arm64Claim.bytesOf (LEBytes.ofByteArray file) = file := by
  apply ByteArray.ext
  apply Array.ext_getElem?
  intro i
  have := Arm64Claim.bytesOf_agree (LEBytes.ofByteArray file) i
  rw [LEBytes.get_ofByteArray] at this
  exact this

/-- **The image digest of a file is its executable digest** (`Digest.sha .executable`), the one the
receipt's native digests record. -/
theorem imageDigest_ofByteArray (file : ByteArray) :
    imageDigest (LEBytes.ofByteArray file) = Digest.sha .executable file := by
  unfold imageDigest
  rw [bytesOf_ofByteArray, Digest.shaList_bytes]

/-- The SHA-256 the inventory lists for an image read from a file is the file's
(`Artifact.Sha256.hashStreaming`, the hash `Native.Trace.inventory` renders). -/
theorem listedDigest_ofByteArray (file : ByteArray) :
    listedDigest (LEBytes.ofByteArray file) = Artifact.Sha256.hashStreaming file := by
  unfold listedDigest
  rw [bytesOf_ofByteArray, Artifact.Sha256.hashList_eq, Artifact.Sha256.hashStreaming_eq_hash]
  cases Artifact.Sha256.hash ⟨file.data.toList.toArray⟩ <;> simp

theorem inventoryLine_bytes (d p : String) :
    ∃ pre, (NativePolicy.inventoryLine d p).toUTF8.data.toList = pre ++ [10] := by
  refine ⟨(d ++ "  " ++ p).toUTF8.data.toList, ?_⟩
  change (d ++ "  " ++ p ++ "\n").toByteArray.data.toList = _
  rw [String.toByteArray_append, ByteArray.data_append, Array.toList_append]
  rfl

/-- **An inventory of lines lists each of its lines**: the bytes of the concatenation of
`inventoryLine`s list every one of them. -/
theorem lists_join : ∀ {ls : List String}, (∀ s ∈ ls, ∃ d p, s = NativePolicy.inventoryLine d p) →
    ∀ {x : String}, x ∈ ls → Lists (String.join ls).toUTF8.data.toList x.toUTF8.data.toList
  | [], _, _, mem => nomatch mem
  | y :: ls, lines, x, mem => by
    have join : (String.join (y :: ls)).toUTF8.data.toList =
        y.toUTF8.data.toList ++ (String.join ls).toUTF8.data.toList := by
      change (String.join (y :: ls)).toByteArray.data.toList = _
      rw [String.join_cons, String.toByteArray_append, ByteArray.data_append, Array.toList_append]
      rfl
    unfold Lists
    rw [join]
    rcases List.mem_cons.mp mem with rfl | hx
    · exact (List.prefix_append (10 :: x.toUTF8.data.toList) _).isInfix
    · have rest := lists_join (fun s hs => lines s (List.mem_cons_of_mem _ hs)) hx
      obtain ⟨d, p, rfl⟩ := lines y (List.mem_cons_self ..)
      obtain ⟨pre, hpre⟩ := inventoryLine_bytes d p
      unfold Lists at rest
      rw [hpre]
      have : (10 :: (pre ++ [10] ++ (String.join ls).toUTF8.data.toList)) =
          (10 :: pre) ++ (10 :: (String.join ls).toUTF8.data.toList) := by simp
      rw [this]
      exact rest.trans (List.suffix_append _ _).isInfix

/-- A text `u` with no newline, and then a newline, inside a concatenation of lines ends one of them. -/
theorem suffix_of_infix_join {u : Bytes} (one : 10 ∉ u) : ∀ {ls : List String},
    (∀ s ∈ ls, ∃ v, s.toUTF8.data.toList = v ++ [10] ∧ 10 ∉ v) →
    u ++ [10] <:+: (String.join ls).toUTF8.data.toList → ∃ s ∈ ls, u ++ [10] <:+ s.toUTF8.data.toList
  | [], _, h => by
    have := h.length_le
    rw [show (String.join []).toUTF8.data.toList = [] from rfl] at this
    simp at this
  | y :: ls, lines, h => by
    obtain ⟨v, hv, inner⟩ := lines y (List.mem_cons_self ..)
    have join : (String.join (y :: ls)).toUTF8.data.toList = v ++ 10 :: (String.join ls).toUTF8.data.toList := by
      change (String.join (y :: ls)).toByteArray.data.toList = _
      rw [String.join_cons, String.toByteArray_append, ByteArray.data_append, Array.toList_append]
      change y.toUTF8.data.toList ++ _ = _
      rw [hv]; simp
    rw [join] at h
    obtain ⟨s, t, eq⟩ := h
    have eq : (s ++ u) ++ 10 :: t = v ++ 10 :: (String.join ls).toUTF8.data.toList := by simpa using eq
    rcases List.append_eq_append_iff.mp eq with ⟨a, ha, hb⟩ | ⟨a, ha, hb⟩
    · rcases a with _ | ⟨x, a⟩
      · exact ⟨y, List.mem_cons_self .., s, by rw [hv, ha]; simp⟩
      · obtain ⟨rfl, -⟩ := List.cons.inj hb
        exact absurd (ha ▸ by simp) inner
    · rcases a with _ | ⟨x, a⟩
      · exact ⟨y, List.mem_cons_self .., s, by rw [hv, ← List.append_nil v, ← ha]; simp⟩
      · obtain ⟨rfl, later⟩ := List.cons.inj hb
        have rest : u ++ [10] <:+: (String.join ls).toUTF8.data.toList := by
          rcases List.append_eq_append_iff.mp ha with ⟨c, -, hd⟩ | ⟨c, -, hd⟩
          · exact absurd (hd ▸ by simp) one
          · rcases c with _ | ⟨z, c⟩
            · exact absurd (show 10 ∈ u from (List.nil_append u ▸ hd) ▸ List.mem_cons_self ..) one
            · obtain ⟨-, rfl⟩ := List.cons.inj hd
              exact ⟨c, t, by rw [later]; simp⟩
        obtain ⟨s, hs, suffix⟩ := suffix_of_infix_join one (fun s hs => lines s (List.mem_cons_of_mem _ hs)) rest
        exact ⟨s, List.mem_cons_of_mem _ hs, suffix⟩

theorem inventoryLine_append (d p : String) : (NativePolicy.inventoryLine d p).toUTF8.data.toList =
    (d.toUTF8.data.toList ++ ("  ".toUTF8.data.toList ++ p.toUTF8.data.toList)) ++ [10] := by
  change (d ++ "  " ++ p ++ "\n").toByteArray.data.toList =
    (d.toByteArray.data.toList ++ ("  ".toByteArray.data.toList ++ p.toByteArray.data.toList)) ++
      "\n".toByteArray.data.toList
  simp only [String.toByteArray_append, ByteArray.data_append, Array.toList_append, List.append_assoc]

/-- **An inventory of other files names no image of `backend`**: lines whose digests have no newline and
whose paths are among `names`, each without a newline, at least as long with the two spaces before it as
`backend`'s image name and not ending in it there, list no digest under that name. -/
theorem not_lists_join {ls names : List String} {backend : Interfaces.BackendKind}
    (lines : ∀ s ∈ ls, ∃ d p, p ∈ names ∧ 10 ∉ d.toUTF8.data.toList ∧ s = NativePolicy.inventoryLine d p)
    (others : ∀ p ∈ names, 10 ∉ "  ".toUTF8.data.toList ++ p.toUTF8.data.toList ∧
      (imageName backend).toUTF8.data.toList.length ≤ ("  ".toUTF8.data.toList ++ p.toUTF8.data.toList).length ∧
      ¬ (imageName backend).toUTF8.data.toList <:+ "  ".toUTF8.data.toList ++ p.toUTF8.data.toList)
    (digest : ByteArray) : ¬ Lists (String.join ls).toUTF8.data.toList (inventoryLineOf digest backend) := by
  intro listed
  have one : 10 ∉ (imageName backend).toUTF8.data.toList := by cases backend <;> decide
  have inside : (imageName backend).toUTF8.data.toList ++ [10] <:+: (String.join ls).toUTF8.data.toList := by
    obtain ⟨s, t, eq⟩ := listed
    unfold inventoryLineOf at eq
    rw [inventoryLine_append] at eq
    rcases s with _ | ⟨x, s⟩
    · exact ⟨(NativePolicy.digestHex digest).toUTF8.data.toList ++ "  ".toUTF8.data.toList, t, by
        simpa using (List.cons.inj eq).2⟩
    · exact ⟨s ++ 10 :: ((NativePolicy.digestHex digest).toUTF8.data.toList ++ "  ".toUTF8.data.toList), t, by
        simpa using (List.cons.inj eq).2⟩
  obtain ⟨_, mem, suffix⟩ := suffix_of_infix_join one (fun s hs => by
    obtain ⟨d, p, hp, hd, rfl⟩ := lines s hs
    exact ⟨_, inventoryLine_append d p, fun h => (List.mem_append.mp h).elim hd (others p hp).1⟩) inside
  obtain ⟨d, p, hp, -, rfl⟩ := lines _ mem
  rw [inventoryLine_append] at suffix
  obtain ⟨s, eq⟩ := suffix
  rw [← List.append_assoc] at eq
  exact (others p hp).2.2 (List.suffix_of_suffix_length_le ⟨s, (List.append_inj_left' eq rfl)⟩
    (List.suffix_append _ _) (others p hp).2.1)

end Verify

end Concrete.NativeImage.CertificateFile

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh).
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.CertificateFile.imageName.eq_1
