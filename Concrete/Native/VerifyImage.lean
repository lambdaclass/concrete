import Concrete.Native.Build

/-!
# `concrete verify-image` (R-0754 milestone 3 part C)

The command both CLIs run (`Native.DevCli`, `nix/PackageCli.lean`):
`concrete verify-image SOURCE.con IMAGE CERTIFICATE --backend llvm|lcb --route checked|unchecked
[--lcb LCB-IMAGE LCB-CERTIFICATE]`.
-/

open System

namespace Concrete.Native

open Concrete Concrete.Driver

/-- **Verify an image's detached certificate**: load the source as `concrete build` does
(`BuildBytes.loadVia` with the CLI's reads: the loaded input, with the source's bytes and path, and
the project's manifest identity), read the image and its detached certificate, and run
`NativeImage.CertificateFile.verify` with the claimed backend and route: the binding, `check`, and
the certificate's observation against the source semantics' observation of the source's program.
With `--lcb` (an LLVM image reached by equivalence, the LCB image and its certificate) `verify`
refuses: a transfer needs the equivalence proof of milestone 3 part B. A bad backend or route is a
usage error (`usage`), a source the CLI cannot load is its refusal; otherwise the verifier's
verdict. The executable evaluates `verify` as compiled code, so its verdict rests on
`P_lean_compiler`; it is not the planned kernel replay `concrete verify` (docs/decisions.md,
2026-12-09 bar item 4). -/
def verifyImage (usage : String) (source image certificate : FilePath) (backend route : String)
    (lcb : Option (FilePath × FilePath)) :
    ExceptT Refusal IO (Except NativeImage.CertificateFile.Refusal Unit) := do
  let kind : Option Interfaces.BackendKind := match backend with
    | "llvm" => some .llvm | "lcb" => some .lcb | _ => none
  let path : Option Interfaces.Route := match route with
    | "checked" => some .checked | "unchecked" => some .unchecked | _ => none
  let (some kind, some path) := (kind, path) | throw (.usageError usage)
  let loaded ← BuildBytes.loadVia source.toString.toUTF8 (BuildBytes.cliLocate source)
    BuildBytes.cliReadManifest BuildBytes.cliReadSource
  toolIO "read the image and its certificate" do
    let read (file : FilePath) : IO ByteArray := IO.FS.readBinFile file
    let imageBytes ← read image
    let text ← read certificate
    let lcbFiles ← lcb.mapM fun (lcbImage, lcbCertificate) => do
      return (NativeImage.Elf64.LEBytes.ofByteArray (← read lcbImage), (← read lcbCertificate).data.toList)
    let claim : NativeImage.CertificateFile.Claim := ⟨kind, path, loaded.input, loaded.resolution.identity⟩
    return (NativeImage.CertificateFile.verify (NativeImage.Elf64.LEBytes.ofByteArray imageBytes) claim
      lcbFiles text.data.toList).map fun _ => ()

/-- The `verify-image` command an argument list names, if it names one. -/
def verifyImageCommand (usage : String) :
    List String → Option (ExceptT Refusal IO (Except NativeImage.CertificateFile.Refusal Unit))
  | ["verify-image", source, image, certificate, "--backend", backend, "--route", route] =>
    some (verifyImage usage source image certificate backend route none)
  | ["verify-image", source, image, certificate, "--backend", backend, "--route", route, "--lcb", lcbImage,
      lcbCertificate] =>
    some (verifyImage usage source image certificate backend route (some (lcbImage, lcbCertificate)))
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
