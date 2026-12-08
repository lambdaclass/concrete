import Concrete.Native.Policy

/-!
# Process start and pinned reads

The primitives the build runner (`Concrete.Native.Runner`) and the package's policy tools
(`nix/NativePolicy.lean`) share: starting a policy executable with exactly its argv, working
directory and complete environment, and reading a pinned file after checking its resolved path
and digest.
-/

open System

namespace Concrete.NativePolicy

/-- How this host starts a child with a complete environment. Lean 4.35.0 clears Darwin's
`environ` to NULL before calling `setenv`, so on Darwin the package passes the Nix-pinned `env`
(`PolicyPlatform.cleanEnvironmentLauncher`), which populates the empty environment after exec. -/
structure Host where
  launcher : Option FilePath

def withContext {α : Type} (context : String) (action : IO α) : IO α := do
  try action
  catch e => throw (IO.userError s!"{context}: {e}")

def commandContext (cmd : FilePath) (args : Array String) (cwd : Option FilePath) : String :=
  s!"{cmd} {repr args} in {cwd.map FilePath.toString |>.getD "current directory"}"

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

/-- Start a planned process using only its authenticated launcher, when one is required. -/
def Job.start (job : Job) : IO (Option ByteArray × IO.Process.Output) := do
  let launcher ← job.launcher.mapM readPinned
  let result ← processOutput ⟨job.launcher.map (·.path)⟩
    job.executable.identity.path job.argv job.cwd job.env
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
