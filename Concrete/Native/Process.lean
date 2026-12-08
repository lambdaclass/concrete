import Concrete.Native.Policy

/-!
# Process start and pinned reads

The build runner’s authorized process boundary and pinned file reads.
-/

open System

namespace Concrete.NativePolicy

def withContext {α : Type} (context : String) (action : IO α) : IO α := do
  try action
  catch e => throw (IO.userError s!"{context}: {e}")

def commandContext (cmd : FilePath) (args : Array String) (cwd : Option FilePath) : String :=
  s!"{cmd} {repr args} in {cwd.map FilePath.toString |>.getD "current directory"}"

/-- The bytes of a pinned file, after checking that its declared path resolves to the policy's
resolved path and that the bytes have the policy's digest. -/
def readPinned (expected : Identity) : IO ByteArray := do
  let resolved ← withContext s!"resolve pinned input {expected.path}" (IO.FS.realPath expected.path)
  unless resolved == expected.resolved do
    throw (IO.userError s!"native tool identity mismatch: {expected.path}")
  let bytes ← withContext s!"read pinned input {expected.path}" (IO.FS.readBinFile resolved)
  unless hexDigest bytes == some expected.digest do
    throw (IO.userError s!"native tool identity mismatch: {expected.path}")
  return bytes

/-- The exact job, including its launcher, authorized by the runner's policy. -/
abbrev AuthorizedJob (policy : Policy) := { job : Job // policy.authorizes job = true }

/-- The runner's sole process boundary. Arguments and launcher come from the same job
whose authorization was checked. -/
def AuthorizedJob.start {policy : Policy} (authorized : AuthorizedJob policy) :
    IO (Option ByteArray × IO.Process.Output) := do
  let job := authorized.val
  let cmd := job.executable.identity.path
  let launcher ← job.launcher.mapM readPinned
  let result ← withContext s!"run {commandContext cmd job.argv job.cwd}" do
    for (key, _) in job.env do
      if key.isEmpty || key.contains '=' || key.contains (Char.ofNat 0) then
        throw (IO.userError s!"invalid environment key: {repr key}")
    let args : IO.Process.SpawnArgs ←
      match job.launcher with
      | some launcher => do
        -- GNU env recognizes assignments after '--' until it sees the command.
        if cmd.toString.contains '=' then
          throw (IO.userError "environment launcher command path contains '='")
        pure {
          cmd := launcher.path.toString
          args := #["-i", "--"] ++ job.env.map (fun (k, v) => k ++ "=" ++ v) ++
            #[cmd.toString] ++ job.argv
          cwd := job.cwd
          inheritEnv := false
        }
      | none => pure {
          cmd := cmd.toString
          args := job.argv
          cwd := job.cwd
          inheritEnv := false
          env := job.env.map fun (k, v) => (k, some v)
        }
    IO.Process.output args
  return (launcher, result)

/-- Verify every file of the policy before making any native tool available to a run. -/
def verifyFiles (p : Policy) : IO Unit :=
  p.files.forM fun file => discard (readPinned file)

/-- Write a new file; fail if the path exists. -/
def writeNew (path : FilePath) (bytes : ByteArray) : IO Unit :=
  withContext s!"create {path}" do
    let handle ← IO.FS.Handle.mk path .writeNew
    handle.write bytes
    handle.flush

end Concrete.NativePolicy
