import Concrete.Native.Policy
import PolicyPlatform

open Lean System

set_option autoImplicit false

/-!
The IO half of the native tool policy for the package's policy tools: loading the anchored
bytes, verifying pinned files and running a typed `Job`. The pure types, decoder and job
constructors are `Concrete.Native.Policy`; the build runner is `Concrete.Native.Runner`.
-/

namespace Concrete.NativePolicy

def withContext {α : Type} (context : String) (action : IO α) : IO α := do
  try action
  catch e => throw (IO.userError s!"{context}: {e}")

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

/-- Verify bytes before making any native tool available to the runner. -/
private def verifyFile (expected : Identity) : IO Unit := do
  let resolved ← withContext s!"resolve pinned input {expected.path}" (IO.FS.realPath expected.path)
  unless resolved == expected.resolved do
    throw (IO.userError s!"native tool identity mismatch: {expected.path}")
  let digest ← withContext s!"hash pinned input {expected.path}" do
    sha256 (← IO.FS.readBinFile expected.path)
  unless digest == expected.digest do
    throw (IO.userError s!"native tool identity mismatch: {expected.path}")

def verifyFiles (p : Policy) : IO Unit :=
  p.files.forM verifyFile

def commandContext (cmd : FilePath) (args : Array String) (cwd : Option FilePath) : String :=
  s!"{cmd} {repr args} in {cwd.map FilePath.toString |>.getD "current directory"}"

def processOutput (cmd : FilePath) (args : Array String) (cwd : Option FilePath)
    (env : Array (String × String)) : IO IO.Process.Output :=
  withContext s!"run {commandContext cmd args cwd}" do
    if let some launcher := cleanEnvironmentLauncher then
      -- Lean 4.35.0 clears Darwin's environ to NULL before calling setenv.
      -- Use the pinned env utility to populate the empty environment after exec.
      IO.Process.output {
        cmd := launcher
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

def checkedOutput (context : String) (result : IO.Process.Output) : IO String := do
  unless result.exitCode == 0 do
    throw (IO.userError s!"{context}: process exited {result.exitCode}\nstdout: {result.stdout}\nstderr: {result.stderr}")
  return result.stdout

def Job.run (job : Job) : IO IO.Process.Output :=
  processOutput job.executable.identity.path job.argv job.cwd job.env

def Job.runChecked (job : Job) : IO String := do
  checkedOutput (commandContext job.executable.identity.path job.argv job.cwd) (← job.run)

end Concrete.NativePolicy
