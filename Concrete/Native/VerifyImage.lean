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
-/

open System

namespace Concrete.Native

open Concrete Concrete.Driver

/-- **Verify an image's detached certificate**: load the source as `concrete build` does
(`BuildBytes.loadVia` with the CLI's reads: the loaded input, with the source's bytes and path, and
the project's manifest identity), read the image, its detached certificate and the build's
published inventory, and run `NativeImage.CertificateFile.verify`: the binding (with the backend
the image's code shows, which the inventory must name, and the compilation route `route`), `check`, and the certificate's
observation against the source semantics' observation of the source's program. With `--lcb` (an
LLVM image reached by equivalence, the LCB image and its certificate) `verify` refuses: a transfer
needs the equivalence proof of milestone 3 part B. A source the CLI cannot load is its refusal,
rendered against the manifest's bytes, which `onManifest` is told when they are read;
otherwise the verifier's verdict. The executable evaluates `verify` as compiled code, so its
verdict rests on `P_lean_compiler`. It is another command than `concrete verify`
(`Native.VerifyCommand`, docs/decisions.md, 2026-12-09 bar item 4), which
has the kernel replay a publication's driver-attested receipts (`<backend>.receipt`) and check the LCB
image that has an image-validated receipt (`Native.Verify.lcbImage`), and recomputes the images' records
in compiled code. -/
def verifyImage (onManifest : ByteArray → IO Unit) (source image certificate inventory : FilePath)
    (lcb : Option (FilePath × FilePath)) (route : Interfaces.Route) :
    ExceptT Refusal IO (Except NativeImage.CertificateFile.Refusal Unit) := do
  let loaded ← BuildBytes.loadVia source.toString.toUTF8 (BuildBytes.cliLocate source)
    (BuildBytes.cliReadManifest onManifest) BuildBytes.cliReadSource
  toolIO "read the image, its certificate and the inventory" do
    let read (file : FilePath) : IO ByteArray := IO.FS.readBinFile file
    let imageBytes ← read image
    let text ← read certificate
    let listing ← read inventory
    let lcbFiles ← lcb.mapM fun (lcbImage, lcbCertificate) => do
      return (NativeImage.Elf64.LEBytes.ofByteArray (← read lcbImage), (← read lcbCertificate).data.toList)
    let claim : NativeImage.CertificateFile.Claim :=
      ⟨route, loaded.input, loaded.resolution.identity, listing.data.toList⟩
    return (NativeImage.CertificateFile.verify (NativeImage.Elf64.LEBytes.ofByteArray imageBytes) claim
      lcbFiles text.data.toList).map fun _ => ()

/-- The `verify-image` command an argument list names, if it names one. `onManifest` is
`verifyImage`'s. -/
def verifyImageCommand (onManifest : ByteArray → IO Unit) :
    List String → Option (ExceptT Refusal IO (Except NativeImage.CertificateFile.Refusal Unit))
  | ["verify-image", source, image, certificate, inventory] =>
    some (verifyImage onManifest source image certificate inventory none .checked)
  | ["verify-image", source, image, certificate, inventory, "--lcb", lcbImage, lcbCertificate] =>
    some (verifyImage onManifest source image certificate inventory (some (lcbImage, lcbCertificate)) .checked)
  | _ => none

/-- Report the verifier's verdict: exit 0 and `verified` when it accepts; exit 1 and the reason
when it refuses. -/
def reportVerdict (verdict : Except NativeImage.CertificateFile.Refusal Unit) : IO UInt32 := do
  match verdict with
  | .ok () =>
    match ← (writeOutput "stdout" IO.getStdout "verified\n").run with
    | .ok () => return 0
    | .error e => return e.exitCode
  | .error refusal =>
    match ← (writeOutput "stderr" IO.getStderr s!"concrete: certificate refused: {refusal.render}\n").run with
    | .ok () => return 1
    | .error e => return e.exitCode

end Concrete.Native
