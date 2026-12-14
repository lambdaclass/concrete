import Concrete.Premises
import Concrete.Native.Build

/-!
# The development CLI's commands

`run` is the whole development CLI (`Main.lean`) except the publication step, which it takes as a
parameter: `Main.lean` passes `Native.buildInto`, and the publication qualification entry point
(`scripts/checks/compiler/publication_control.lean`) passes `Native.buildIntoControlled`. Both entry points therefore
select, build and verify a program by the same code and differ only in the qualification barrier.
-/

open System

namespace Concrete.Native.DevCli

open Concrete Concrete.Driver Concrete.NativePolicy

/-- The publication step: publish a selection built with a verified policy into a directory. -/
abbrev Publish := Policy → FilePath → Selection → ExceptT Refusal IO Unit

def usage : String :=
  "usage: concrete build SOURCE.con -o OUTPUT-DIRECTORY [--backend llvm|lcb] | " ++
    "concrete verify-image SOURCE.con IMAGE CERTIFICATE --backend llvm|lcb --route checked|unchecked " ++
    "[--lcb LCB-IMAGE LCB-CERTIFICATE] | concrete facts | concrete help"

private def requiredEnv (name : String) : IO String := do
  let some value ← IO.getEnv name
    | throw (IO.userError s!"{name} is missing; run concrete in the Nix development shell")
  return value

/-- Report a refusal, rendered against the source `build` read, if it read one. -/
private def report (source : Option ConcreteSpec.StageInterface.Source) (refusal : Refusal) :
    IO UInt32 := do
  match ← (writeOutput "stderr" IO.getStderr ((refusal.renderIn source).push '\n')).run with
  | .ok () => return refusal.exitCode
  | .error outputFailure => return outputFailure.exitCode

private def build (publish : Publish) (read : IO.Ref (Option ConcreteSpec.StageInterface.Source))
    (source dir : FilePath) (backend : Option String) : ExceptT Refusal IO Unit := do
  let kind : Option Interfaces.BackendKind := backend.bind fun
    | "llvm" => some .llvm | "lcb" => some .lcb | _ => none
  let selectedTarget ← IO.mkRef none
  let selection ← selectBuild source kind
    (do
      let target ← toolIO "detect native target" do
        IO.ofExcept (Target.decode (← requiredEnv "CONCRETE_NATIVE_TARGET"))
      selectedTarget.set (some target)
      return target.lcb)
    (fun input => read.set (some input.stageSource))
  let some target ← selectedTarget.get | throw (.internal "cannot determine the native target")
  let policy ← toolIO "load the development native tool policy" do
    let policy ← loadFromStore target (← requiredEnv "CONCRETE_NATIVE_POLICY")
    verifyFiles policy
    return policy
  publish policy dir selection

/-- **`concrete verify-image`** (R-0754 milestone 3 part C): load the source as `concrete build` does
(`BuildBytes.loadVia` with the CLI's reads: its bytes and the project's manifest identity), read
the image and its detached certificate, and run `NativeImage.CertificateFile.verify` with the
claimed backend and route (and, for an LLVM image reached by equivalence, the LCB image and its
certificate). Exit 0 and `verified` when it accepts; exit 1 and the reason when it refuses. The
executable evaluates `verify` as compiled code, so its verdict rests on `P_lean_compiler`; it is
not the planned kernel replay `concrete verify` (docs/decisions.md, 2026-12-09 bar item 4). -/
private def verifyCommand (source image certificate : FilePath) (backend route : String)
    (lcb : Option (FilePath × FilePath)) : IO UInt32 := do
  let kind : Option Interfaces.BackendKind := match backend with
    | "llvm" => some .llvm | "lcb" => some .lcb | _ => none
  let path : Option Interfaces.Route := match route with
    | "checked" => some .checked | "unchecked" => some .unchecked | _ => none
  let (some kind, some path) := (kind, path) | report none (.usageError usage)
  let loaded ← BuildBytes.loadVia source.toString.toUTF8 (BuildBytes.cliLocate source)
    BuildBytes.cliReadManifest BuildBytes.cliReadSource |>.run
  match loaded with
  | .error e => report none e
  | .ok loaded =>
    let read (file : FilePath) : IO ByteArray := IO.FS.readBinFile file
    let imageBytes ← read image
    let text ← read certificate
    let lcbFiles ← lcb.mapM fun (lcbImage, lcbCertificate) => do
      return (NativeImage.Elf64.LEBytes.ofByteArray (← read lcbImage), (← read lcbCertificate).data.toList)
    let claim : NativeImage.CertificateFile.Claim :=
      ⟨kind, path, loaded.input.source.data.toList, loaded.resolution.identity⟩
    match NativeImage.CertificateFile.verify (NativeImage.Elf64.LEBytes.ofByteArray imageBytes) claim lcbFiles
        text.data.toList with
    | .ok _ =>
      match ← (writeOutput "stdout" IO.getStdout "verified\n").run with
      | .ok () => return 0
      | .error e => return e.exitCode
    | .error refusal =>
      match ← (writeOutput "stderr" IO.getStderr s!"concrete: certificate refused: {refusal.render}\n").run with
      | .ok () => return 1
      | .error e => return e.exitCode

/-- The development CLI with `publish` as its publication step. -/
def run (publish : Publish) (args : List String) : IO UInt32 := do
  match args with
  | ["verify-image", source, image, certificate, "--backend", backend, "--route", route] =>
    try verifyCommand source image certificate backend route none
    catch e => report none (.internal (toString e))
  | ["verify-image", source, image, certificate, "--backend", backend, "--route", route, "--lcb", lcbImage,
      lcbCertificate] =>
    try verifyCommand source image certificate backend route (some (lcbImage, lcbCertificate))
    catch e => report none (.internal (toString e))
  | _ =>
  let read ← IO.mkRef none
  let result ← try
    match args with
      | ["help"] | ["--help"] => (writeOutput "stdout" IO.getStdout (usage.push '\n')).run
      | ["facts"] =>
        (writeOutput "stdout" IO.getStdout ("\n".intercalate Premises.trustedBaseLines ++ "\n")).run
      | ["build", source, "-o", dir] => (build publish read source dir none).run
      | ["build", source, "-o", dir, "--backend", backend] =>
        if backend == "llvm" || backend == "lcb" then (build publish read source dir (some backend)).run
        else pure (.error (.usageError usage))
      | _ => pure (.error (.usageError usage))
  catch e => pure (.error (.internal (toString e)))
  match result with
  | .ok () => return 0
  | .error e => report (← read.get) e

end Concrete.Native.DevCli
