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

/-- Construct clean-environment dispatch arguments. On Darwin the pinned env launcher
installs the environment after exec, avoiding Lean's Darwin environment-reset limitation. -/
def dispatchArgs (executable : FilePath) (launcher : Option FilePath) (argv : Array String)
    (cwd : Option FilePath) (env : Array (String × String)) : IO.Process.SpawnArgs :=
  match launcher with
  | some launcher => {
    cmd := launcher.toString
    args := #["-i", "--"] ++ env.map (fun (k, v) => k ++ "=" ++ v) ++
      #[executable.toString] ++ argv
    cwd
    inheritEnv := false
  }
  | none => {
    cmd := executable.toString
    args := argv
    cwd
    inheritEnv := false
    env := env.map fun (k, v) => (k, some v)
  }

/-- The complete dispatch for the exact job checked against the policy. -/
def AuthorizedJob.spawnArgs {policy : Policy} (authorized : AuthorizedJob policy) :
    IO.Process.SpawnArgs :=
  let job := authorized.val
  dispatchArgs job.executable.identity.path (job.launcher.map (·.path)) job.argv job.cwd job.env

theorem AuthorizedJob.spawnArgs_dispatch {policy : Policy} (authorized : AuthorizedJob policy) :
    let job := authorized.val
    let args := authorized.spawnArgs
    job.executable ∈ policy.executables ∧ job.launcher = policy.launcher ∧
      args.cwd = some job.cwd ∧ args.inheritEnv = false ∧
      match policy.launcher with
      | none => args.cmd = job.executable.identity.path.toString ∧ args.args = job.argv ∧
          args.env = job.env.map (fun (k, v) => (k, some v))
      | some launcher => args.cmd = launcher.path.toString ∧ args.env = #[] ∧
          args.args = #["-i", "--"] ++ job.env.map (fun (k, v) => k ++ "=" ++ v) ++
            #[job.executable.identity.path.toString] ++ job.argv := by
  have authorizedFields : authorized.val.executable ∈ policy.executables ∧
      authorized.val.launcher = policy.launcher := of_decide_eq_true authorized.property
  refine ⟨authorizedFields.1, authorizedFields.2, ?_⟩
  cases h : policy.launcher <;> simp [spawnArgs, dispatchArgs, authorizedFields.2, h]

def AuthorizedJob.checkEnvironment {policy : Policy} (authorized : AuthorizedJob policy) :
    IO Unit := do
  let job := authorized.val
  for (key, _) in job.env do
    if key.isEmpty || key.contains '=' || key.contains (Char.ofNat 0) then
      throw (IO.userError s!"invalid environment key: {repr key}")
  -- GNU env recognizes assignments after '--' until it sees the command.
  if job.launcher.isSome && job.executable.identity.path.toString.contains '=' then
    throw (IO.userError "environment launcher command path contains '='")

/-- The runner's sole process boundary. -/
def AuthorizedJob.start {policy : Policy} (authorized : AuthorizedJob policy) :
    IO (Option ByteArray × IO.Process.Output) := do
  let job := authorized.val
  let launcher ← job.launcher.mapM readPinned
  try
    authorized.checkEnvironment
    let result ← IO.Process.output authorized.spawnArgs
    return (launcher, result)
  catch e =>
    throw (IO.userError s!"run {commandContext job.executable.identity.path job.argv job.cwd}: {e}")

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
