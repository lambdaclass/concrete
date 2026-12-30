import Concrete.Native.Build

/-!
# `concrete verify-image` (R-0754 milestone 3 part C)

The command both CLIs run (`Native.DevCli`, `nix/PackageCli.lean`):
`concrete verify-image SOURCE.con IMAGE CERTIFICATE INVENTORY [--lcb LCB-IMAGE LCB-CERTIFICATE]`,
where `INVENTORY` is the `sha256sum` inventory `concrete build` published beside the image
(`<backend>.link.sha256`). The command takes no backend and no route: the verifier derives the
backend from the image's code and requires the inventory to name that backend
(`CertificateFile.bindingOf`), and the command expects the `checked` route, the one `concrete build`
selects (`Driver.selectBuild`), so it refuses a certificate of an image compiled on the unchecked
route.

Both CLIs run the compiled verifier (`ImageFiles.verify`). The development CLI then has the Lean kernel
check an LCB image (`VerifyCommand.imageVerdict`: the theorem `Verify.lcbImage p = true` that
`concrete verify` checks), and its `verify-image --compiled` evaluates the same term in compiled code.
The installed CLI has no library to import, so no kernel checks an image there, and its line says so
(`compiledLine`). Neither reads a receipt, so the command does not depend on which executable
published the image: an image the installed compiler published is checked by the kernel with the
development CLI of a checkout. That the receipt is this compiler's is another command's check:
`concrete verify` (`Native.VerifyCommand`, docs/decisions.md, 2026-12-09 bar item 4).
-/

open System

namespace Concrete.Native

open Concrete Concrete.Driver

/-- What `concrete verify-image` reads: the source loaded as `concrete build` loads it, the compilation
route the certificate must name, and the bytes of the image, its detached certificate and the build's
published inventory, with `lcb`, for an LLVM image reached by equivalence, the LCB image and its
certificate. Each file is read once, so every check of the command is of the same bytes. -/
structure ImageFiles where
  route : Interfaces.Route
  loaded : Loaded
  image : ByteArray
  certificate : ByteArray
  inventory : ByteArray
  lcb : Option (ByteArray × ByteArray)

/-- Load the source as `concrete build` does (`BuildBytes.loadVia` with the CLI's reads) and read the
files. A source the CLI cannot load is its refusal, rendered against the manifest's bytes, which
`onManifest` is told when they are read. -/
def readImageFiles (onManifest : ByteArray → IO Unit) (source image certificate inventory : FilePath)
    (lcb : Option (FilePath × FilePath)) (route : Interfaces.Route) : ExceptT Refusal IO ImageFiles := do
  let loaded ← BuildBytes.loadVia source.toString.toUTF8 (BuildBytes.cliLocate source)
    (BuildBytes.cliReadManifest onManifest) BuildBytes.cliReadSource
  toolIO "read the image, its certificate and the inventory" do
    let read (file : FilePath) : IO ByteArray := IO.FS.readBinFile file
    return ⟨route, loaded, ← read image, ← read certificate, ← read inventory,
      ← lcb.mapM fun (image, certificate) => return (← read image, ← read certificate)⟩

/-- **Verify an image's detached certificate in compiled code** (`NativeImage.CertificateFile.verify`):
the binding (with the backend the image's code shows, which the inventory must name, and the compilation
route), `check`, and the certificate's observation against the source semantics' observation of the
source's program. With `lcb` `verify` refuses: a transfer needs the equivalence proof of milestone 3
part B. The executable evaluates `verify` as compiled code, so its verdict rests on `P_lean_compiler`. -/
def ImageFiles.verify (f : ImageFiles) : Except NativeImage.CertificateFile.Refusal Unit :=
  (NativeImage.CertificateFile.verify (.ofByteArray f.image)
    ⟨f.route, f.loaded.input, f.loaded.resolution.identity, f.inventory.data.toList⟩
    (f.lcb.map fun (image, certificate) => (.ofByteArray image, certificate.data.toList))
    f.certificate.data.toList).map fun _ => ()

/-- `concrete verify-image`'s verdict on the files: the line it prints, or why it refuses. The installed
CLI's is `compiledVerdict`; the development CLI's also has the kernel check an LCB image
(`VerifyCommand.imageVerdict`). -/
abbrev ImageVerdict := ImageFiles → ExceptT Refusal IO (Except String String)

/-- The line of an acceptance by compiled code alone. It says that no kernel checked the image, so it
cannot be read as the kernel's verdict, whose line starts `verified; the kernel checked`. -/
def compiledLine : String := "checked in compiled code, not by the Lean kernel: the image's certificate"

/-- The compiled verifier's verdict. -/
def compiledVerdict : ImageVerdict := fun files =>
  return match files.verify with
    | .ok () => .ok compiledLine
    | .error refusal => .error s!"certificate refused: {refusal.render}"

/-- The `verify-image` command an argument list names, if it names one, with the CLI's `verdict`.
`onManifest` is `readImageFiles`'s. -/
def verifyImageCommand (onManifest : ByteArray → IO Unit) (verdict : ImageVerdict) :
    List String → Option (ExceptT Refusal IO (Except String String))
  | ["verify-image", source, image, certificate, inventory] =>
    some (readImageFiles onManifest source image certificate inventory none .checked >>= verdict)
  | ["verify-image", source, image, certificate, inventory, "--lcb", lcbImage, lcbCertificate] =>
    some (readImageFiles onManifest source image certificate inventory (some (lcbImage, lcbCertificate)) .checked
      >>= verdict)
  | _ => none

/-- Report a verdict: exit 0 and its line when the command accepts; exit 1 and the reason when it
refuses. -/
def reportVerdict (verdict : Except String String) : IO UInt32 := do
  match verdict with
  | .ok line =>
    match ← (writeOutput "stdout" IO.getStdout (line.push '\n')).run with
    | .ok () => return 0
    | .error e => return e.exitCode
  | .error reason =>
    match ← (writeOutput "stderr" IO.getStderr s!"concrete: {reason}\n").run with
    | .ok () => return 1
    | .error e => return e.exitCode

end Concrete.Native
