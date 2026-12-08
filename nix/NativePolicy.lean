import Concrete.Native.Process
import PolicyPlatform

open Lean System

set_option autoImplicit false

/-!
The package's view of the native tool policy: loading the anchored bytes and running a typed `Job`
on this platform. The pure types, decoder and job constructors are `Concrete.Native.Policy`; process
start and pinned reads are `Concrete.Native.Process`, shared with the build runner.
-/

namespace Concrete.NativePolicy

/-- How this host starts a child with a complete environment. Lean 4.35.0 clears Darwin's
`environ` to NULL before calling `setenv`, so on Darwin the package passes the Nix-pinned `env`
(`PolicyPlatform.cleanEnvironmentLauncher`), which populates the empty environment after exec. -/
structure Host where
  launcher : Option FilePath

/-- Start `cmd` with exactly `args`, `cwd` and the complete environment `env`. -/
def processOutput (host : Host) (cmd : FilePath) (args : Array String) (cwd : Option FilePath)
    (env : Array (String × String)) : IO IO.Process.Output :=
  withContext s!"run {commandContext cmd args cwd}" do
    for (key, _) in env do
      if key.isEmpty || key.contains '=' || key.contains (Char.ofNat 0) then
        throw (IO.userError s!"invalid environment key: {repr key}")
    if let some launcher := host.launcher then
      -- GNU env recognizes assignments after '--' until it sees the command.
      if cmd.toString.contains '=' then
        throw (IO.userError "environment launcher command path contains '='")
      IO.Process.output {
        cmd := launcher.toString
        args := #["-i", "--"] ++ env.map (fun (k, v) => k ++ "=" ++ v) ++ #[cmd.toString] ++ args
        cwd
        inheritEnv := false
      }
    else
      IO.Process.output {
        cmd := cmd.toString
        args
        cwd
        inheritEnv := false
        env := env.map fun (k, v) => (k, some v)
      }

/-- This platform's process start (`PolicyPlatform.cleanEnvironmentLauncher`). -/
def host : Host := ⟨cleanEnvironmentLauncher.map FilePath.mk⟩

def verifyInstalledFiles (p : Policy) : IO Unit := do
  unless p.launcher.map (·.path) == host.launcher do
    throw (IO.userError "native policy launcher differs from configured launcher")
  verifyFiles p

def sha256 (bytes : ByteArray) : IO String := do
  let some digest := hexDigest bytes | throw (IO.userError "SHA-256 input too large")
  return digest

def load (target : Target) (digest : String) (path : FilePath) : IO Policy := do
  withContext s!"load native tool policy {path}" do
    let bytes ← IO.FS.readBinFile path
    unless (← sha256 bytes) == digest do
      throw (IO.userError "native tool policy digest mismatch")
    let some raw := String.fromUTF8? bytes | throw (IO.userError "invalid native tool policy UTF-8")
    IO.ofExcept (decode target raw)

def identify (path : FilePath) : IO Identity := do
  withContext s!"identify native policy input {path}" do
    let resolved ← IO.FS.realPath path
    return ⟨path, resolved, ← sha256 (← IO.FS.readBinFile resolved)⟩

def checkedOutput (context : String) (result : IO.Process.Output) : IO String := do
  unless result.exitCode == 0 do
    throw (IO.userError s!"{context}: process exited {result.exitCode}\nstdout: {result.stdout}\nstderr: {result.stderr}")
  return result.stdout

-- Qualification deliberately compares jobs with modified environments and launchers.
def Job.run (job : Job) : IO IO.Process.Output := do
  discard (job.launcher.mapM readPinned)
  processOutput ⟨job.launcher.map (·.path)⟩ job.executable.identity.path job.argv job.cwd job.env

def Job.runChecked (job : Job) : IO String := do
  checkedOutput (commandContext job.executable.identity.path job.argv job.cwd) (← job.run)

end Concrete.NativePolicy
