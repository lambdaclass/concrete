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
    let (bytes, actual) ← readWithDigest (← IO.FS.realPath path) true
    let some actual := actual | throw (IO.userError "SHA-256 input too large")
    unless actual == digest do
      throw (IO.userError "native tool policy digest mismatch")
    let some raw := String.fromUTF8? bytes | throw (IO.userError "invalid native tool policy UTF-8")
    IO.ofExcept (decode target raw)

def identify (path : FilePath) : IO Identity := do
  withContext s!"identify native policy input {path}" do
    let resolved ← IO.FS.realPath path
    let (_, digest) ← readWithDigest resolved false
    let some digest := digest | throw (IO.userError "SHA-256 input too large")
    return ⟨path, resolved, digest⟩

def checkedOutput (context : String) (result : IO.Process.Output) : IO String := do
  unless result.exitCode == 0 do
    throw (IO.userError s!"{context}: process exited {result.exitCode}\nstdout: {result.stdout}\nstderr: {result.stderr}")
  return result.stdout

def Job.run (job : Job) : IO IO.Process.Output :=
  (·.2) <$> job.start

def Job.runChecked (job : Job) : IO String := do
  checkedOutput (commandContext job.executable.identity.path job.argv job.cwd) (← job.run)

end Concrete.NativePolicy
