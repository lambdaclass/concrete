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

/-- Start a qualification harness child, such as the installed CLI or a fixture image. -/
def harnessChild (cmd : FilePath) (args : Array String) (cwd : Option FilePath)
    (env : Array (String × String)) : IO IO.Process.Output :=
  withContext s!"run {commandContext cmd args cwd}" do
    let launcher := cleanEnvironmentLauncher.filter (fun _ => !env.isEmpty)
    IO.Process.output (dispatchArgs cmd (launcher.map FilePath.mk) args cwd env)

def verifyInstalledFiles (p : Policy) : IO Unit := do
  unless p.launcher.map (·.path) == cleanEnvironmentLauncher.map FilePath.mk do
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

def Job.run (job : Job) (policy : Policy) : IO IO.Process.Output := do
  if authorized : policy.authorizes job = true then
    (·.2) <$> AuthorizedJob.start (policy := policy) ⟨job, authorized⟩
  else
    throw (IO.userError s!"native executable or launcher is not authorized: {job.executable.identity.path}")

def Job.runChecked (job : Job) (policy : Policy) : IO String := do
  checkedOutput (commandContext job.executable.identity.path job.argv job.cwd) (← job.run policy)

end Concrete.NativePolicy
