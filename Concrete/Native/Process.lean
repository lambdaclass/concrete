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

/-- The one policy load of both CLIs: decode the bytes at `path` only if their SHA-256 is `digest`.
The bytes hashed are the bytes decoded. -/
def load (target : Target) (digest : String) (path : FilePath) : IO Policy := do
  withContext s!"load native tool policy {path}" do
    let (bytes, actual) ← readWithDigest (← IO.FS.realPath path) true
    let some actual := actual | throw (IO.userError "SHA-256 input too large")
    unless actual == digest do
      throw (IO.userError "native tool policy digest mismatch")
    let some raw := String.fromUTF8? bytes | throw (IO.userError "invalid native tool policy UTF-8")
    IO.ofExcept (decode target raw)

/-- A policy named by the environment (the development CLI's `CONCRETE_NATIVE_POLICY`, the census
check's policies): `path` must be `tool-policy.json` at the root of a Nix store object, loaded by
`load` against the digest the same object's `PolicyAnchor.lean` records (`anchorDigest`), the
module the installed CLI compiles in. The environment names the store object, so this adds no trust
root beyond it; it binds the policy bytes to their generator's record, as the installed CLI does. -/
def loadFromStore (target : Target) (path : FilePath) : IO Policy := do
  let root ← IO.ofExcept (storeRoot path)
  unless path.toString == (root / "tool-policy.json").toString do
    throw (IO.userError s!"not the tool-policy.json of a Nix store object: {path}")
  let anchor := root / "PolicyAnchor.lean"
  let digest ← withContext s!"read native tool policy anchor {anchor}" do
    IO.ofExcept (anchorDigest target (← IO.FS.readFile anchor))
  load target digest path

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
Pin reads assume store paths are not replaced during the build (the catalog's build
orchestration premise).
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
