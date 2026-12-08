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

/-- Read to EOF using bounded buffers. Check the path itself before opening it.
Pin aliases are resolved and compared with the policy before reaching this function. -/
private def digestFile (path : FilePath) (retain : Bool) (checkSweep : IO Unit) :
    IO (ByteArray × Option String) := do
  checkSweep
  let metadata ← path.symlinkMetadata
  unless metadata.type == .file do
    throw (IO.userError s!"not a regular file: {path}")
  checkSweep
  let handle ← IO.FS.Handle.mk path .read
  let mut stream := Artifact.Sha256.Stream.empty
  let mut bytes := ByteArray.emptyWithCapacity (if retain then metadata.byteSize.toNat else 0)
  repeat
    checkSweep
    let chunk ← handle.read (64 * 1024)
    if chunk.isEmpty then break
    stream := stream.update chunk
    if retain then
      bytes := bytes ++ chunk
  return (bytes, stream.finish.map digestHex)

/-- Read a regular file, optionally retaining the exact bytes passed to the digest. -/
def readWithDigest (path : FilePath) (retain : Bool) : IO (ByteArray × Option String) :=
  digestFile path retain (pure ())

private def checkPinned (expected : Identity) (retain : Bool)
    (checkSweep : IO Unit := pure ()) : IO ByteArray := do
  checkSweep
  let resolved ← withContext s!"resolve pinned input {expected.path}" (IO.FS.realPath expected.path)
  unless resolved == expected.resolved do
    throw (IO.userError s!"native tool identity mismatch: {expected.path}")
  let (bytes, digest) ← withContext s!"read pinned input {expected.path}"
    (digestFile resolved retain checkSweep)
  unless digest == some expected.digest do
    throw (IO.userError s!"native tool identity mismatch: {expected.path}")
  return bytes

/-- The bytes of a pinned file, after checking its resolved path and the digest of those bytes. -/
def readPinned (expected : Identity) : IO ByteArray :=
  checkPinned expected true

/-- Start a planned process using only its authenticated launcher, when one is required. -/
def Job.start (job : Job) : IO (Option ByteArray × IO.Process.Output) := do
  let launcher ← job.launcher.mapM readPinned
  let result ← processOutput ⟨job.launcher.map (·.path)⟩
    job.executable.identity.path job.argv job.cwd job.env
  return (launcher, result)

private structure Sweep where
  next : Nat := 0
  failure : Option (Nat × IO.Error) := none

private def Sweep.shouldStop (s : Sweep) (index : Nat) : Bool :=
  s.failure.any fun (failed, _) => failed < index

-- Both claiming an index and lowering the failure index are atomic reference updates.
private def verifyWorker (files : Array Identity) (sweep : IO.Ref Sweep)
    (beforeCheck : Nat → IO (Option Nat) → IO Unit) : IO Unit := do
  repeat
    let claim ← sweep.modifyGet fun s =>
      if s.failure.isSome then (none, s)
      else match files[s.next]? with
        | none => (none, s)
        | some file => (some (s.next, file), { s with next := s.next + 1 })
    let some (index, file) := claim | break
    let checkSweep : IO Unit := do
      if (← sweep.get).shouldStop index then
        throw (IO.userError "pin verification stopped after an earlier failure")
    try
      beforeCheck index (return (← sweep.get).failure.map Prod.fst)
      discard (checkPinned file false checkSweep)
    catch e =>
      sweep.modify fun s =>
        if s.shouldStop index then s else { s with failure := some (index, e) }

/-- Run the pin sweep with a scheduling hook for controls. The hook runs before the
real pin check and can observe the index of the currently recorded failure. -/
def verifyFilesWith (p : Policy) (beforeCheck : Nat → IO (Option Nat) → IO Unit) : IO Unit := do
  let files := p.files
  let sweep ← IO.mkRef ({} : Sweep)
  let tasks ← (List.range (min 4 files.size)).mapM fun _ =>
    IO.asTask (verifyWorker files sweep beforeCheck)
  let results ← tasks.mapM fun task => IO.wait task
  let failure := (← sweep.get).failure
  if let some (_, e) := failure then throw e
  for result in results do
    IO.ofExcept result

/-- Workers claim pins in policy order. On failure, every earlier claim can finish and later
claims stop between reads. Join all workers before returning the lowest-index error.
The regular-file check rejects special files already present. Lean's file API cannot
interrupt a read in progress or atomically combine the file-type check with open.
Pin reads assume store paths are not replaced during the build (`P_build_orchestration`).
Replacement or a stalled filesystem can make the sweep wait. Acceptance still requires
the digest of the bytes read to match the pin. -/
def verifyFiles (p : Policy) : IO Unit :=
  verifyFilesWith p fun _ _ => pure ()

/-- Write a new file; fail if the path exists. -/
def writeNew (path : FilePath) (bytes : ByteArray) : IO Unit :=
  withContext s!"create {path}" do
    let handle ← IO.FS.Handle.mk path .writeNew
    handle.write bytes
    handle.flush

end Concrete.NativePolicy
