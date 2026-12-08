import Lean.Data.Json
import Concrete.Artifact.Sha256
import PolicyPlatform

open Lean System

set_option autoImplicit false

namespace Concrete.NativePolicy

inductive Target where
  | x86Linux | armLinux | armDarwin
  deriving BEq, Repr

def Target.name : Target → String
  | .x86Linux => "x86_64-linux"
  | .armLinux => "aarch64-linux"
  | .armDarwin => "aarch64-darwin"

def Target.triple : Target → String
  | .x86Linux => "x86_64-unknown-linux-musl"
  | .armLinux => "aarch64-unknown-linux-musl"
  | .armDarwin => "arm64-apple-macosx" ++ macOSDeploymentTarget

def Target.decode (s : String) : Except String Target :=
  match s with
  | "x86_64-linux" => .ok .x86Linux
  | "aarch64-linux" => .ok .armLinux
  | "aarch64-darwin" => .ok .armDarwin
  | _ => .error s!"unsupported native policy target: {s}"

structure Identity where
  path : FilePath
  resolved : FilePath
  digest : String
  deriving BEq

structure Tool where
  identity : Identity
  revision : String
  deriving BEq

structure Musl where
  readelf : Tool
  crt1 : Identity
  crti : Identity
  crtn : Identity
  libc : Identity

structure DarwinSDK where
  libSystem : Identity
  stubs : Array Identity
  launcher : Identity

inductive Platform where
  | x86Linux (musl : Musl)
  | armLinux (musl : Musl)
  | armDarwin (sdk : DarwinSDK)

structure Policy where
  clang : Tool
  linker : Tool
  objdump : Tool
  sysroot : FilePath
  platform : Platform
  runtimeLibraries : Array Identity
  closure : Std.TreeMap String String

def Policy.target (p : Policy) : Target :=
  match p.platform with
  | .x86Linux _ => .x86Linux
  | .armLinux _ => .armLinux
  | .armDarwin _ => .armDarwin

def require (condition : Bool) (message : String) : Except String Unit :=
  unless condition do throw message

def withContext {α : Type} (context : String) (action : IO α) : IO α := do
  try action
  catch e => throw (IO.userError s!"{context}: {e}")

def fields (j : Json) (names : List String) : Except String Unit := do
  let obj ← j.getObj?
  require (obj.size == names.length && names.all obj.contains)
    s!"expected fields {names}, found {obj.toList.map Prod.fst}"

def field {α : Type} [FromJson α] (j : Json) (key : String) : Except String α :=
  (j.getObjValAs? α key).mapError fun e => s!"{key}: {e}"

private def nix32 (c : Char) : Bool := "0123456789abcdfghijklmnpqrsvwxyz".contains c

def storeRoot (path : FilePath) : Except String FilePath := do
  let "" :: "nix" :: "store" :: name :: parts := path.toString.splitOn "/"
    | throw s!"not an absolute Nix store path: {path}"
  let hash := (name.take 32).toString
  let suffix := (name.drop 32).toString
  require (hash.length == 32 && hash.toList.all nix32 && suffix.startsWith "-" &&
    suffix.length > 1 && suffix.toList.all (fun c => c.isAlphanum || "+-._?=".contains c) &&
    parts.all (fun part => !part.isEmpty && part != "." && part != ".." &&
      !part.contains (Char.ofNat 0))) s!"noncanonical Nix store path: {path}"
  return FilePath.mk ("/nix/store/" ++ name)

def validDigest (s : String) : Bool :=
  s.length == 64 && s.toList.all fun c => "0123456789abcdef".contains c

def sha256 (bytes : ByteArray) : IO String := do
  let some digest := Artifact.Sha256.hash bytes | throw (IO.userError "SHA-256 input too large")
  let hex := "0123456789abcdef".toList.toArray
  return String.ofList <| digest.data.toList.flatMap fun b => [hex[b.toNat / 16]!, hex[b.toNat % 16]!]

private def decodeIdentity (j : Json) : Except String Identity := do
  fields j ["path", "resolvedPath", "sha256"]
  let path := FilePath.mk (← field j "path")
  let resolved := FilePath.mk (← field j "resolvedPath")
  discard (storeRoot path)
  discard (storeRoot resolved)
  let digest ← field j "sha256"
  require (validDigest digest) s!"invalid file SHA-256: {path}"
  return ⟨path, resolved, digest⟩

private def decodeTool (j : Json) : Except String Tool := do
  fields j ["file", "revision"]
  let revision : String ← field j "revision"
  require (!revision.isEmpty && revision.toList.all (fun c => c.isAlphanum || ".-+".contains c))
    "invalid tool revision"
  return ⟨← decodeIdentity (← field j "file"), revision⟩

def Policy.files (p : Policy) : Array Identity :=
  #[p.clang.identity, p.linker.identity, p.objdump.identity] ++
  (match p.platform with
  | .x86Linux m | .armLinux m => #[m.readelf.identity, m.crt1, m.crti, m.crtn, m.libc]
  | .armDarwin sdk => #[sdk.libSystem, sdk.launcher] ++ sdk.stubs) ++ p.runtimeLibraries

private def decodeFiles (entries : Array Json) : Except String (Array Identity) := do
  let files ← entries.mapM decodeIdentity
  let mut previous := ""
  for file in files do
    require (previous < file.path.toString) "file paths must be unique and sorted"
    previous := file.path.toString
  return files

/-- Schema 2 uses canonical compact Lean JSON plus one LF. Reserialization also rejects duplicate
    keys, whitespace variants and escape variants that the general JSON parser accepts. -/
def decode (expected : Target) (raw : String) : Except String Policy := do
  let j ← Json.parse raw
  require (raw == j.compress ++ "\n") "noncanonical native tool policy"
  fields j ["schemaVersion", "target", "sysroot", "clang", "linker", "objdump",
    "platform", "runtimeLibraries", "storeClosure"]
  require ((← field (α := Nat) j "schemaVersion") == 2) "unsupported native tool policy schema"
  require ((← field (α := String) j "target") == expected.name) "native tool policy target mismatch"
  let sysroot := FilePath.mk (← field j "sysroot")
  discard (storeRoot sysroot)
  let platform : Json ← field j "platform"
  let input (role : String) := do decodeIdentity (← field platform role)
  let plat ← match expected with
    | .armDarwin => do
      fields platform ["libSystem", "stubs", "launcher"]
      let dylib ← input "libSystem"
      require (dylib.path == sysroot / "usr/lib/libSystem.tbd") "invalid SDK linker input"
      let stubs ← decodeFiles (← field platform "stubs")
      let stubPrefix := (sysroot / "usr/lib").toString ++ "/"
      for stub in stubs do
        require (stub.path.toString.startsWith stubPrefix && stub.path.toString.endsWith ".tbd" &&
          stub.path != dylib.path) s!"invalid SDK stub path {stub.path} for sysroot {sysroot}"
      let launcher ← input "launcher"
      require (launcher.path.fileName == some "env") "invalid environment launcher basename"
      pure (.armDarwin ⟨dylib, stubs, launcher⟩)
    | .x86Linux | .armLinux => do
      fields platform ["readelf", "crt1", "crti", "crtn", "libc"]
      let m : Musl := ⟨← decodeTool (← field platform "readelf"), ← input "crt1", ← input "crti",
        ← input "crtn", ← input "libc"⟩
      require (m.readelf.identity.path.fileName == some "llvm-readelf") "invalid readelf basename"
      for (entry, basename) in [(m.crt1, "crt1.o"), (m.crti, "crti.o"), (m.crtn, "crtn.o"),
          (m.libc, "libc.a")] do
        require (entry.path == sysroot / "lib" / basename) s!"invalid musl input: {basename}"
      pure (if expected == .x86Linux then .x86Linux m else .armLinux m)
  let runtime ← decodeFiles (← field j "runtimeLibraries")
  require (!runtime.isEmpty) "empty runtime library list"
  let mut closure : Std.TreeMap String String := {}
  for (path, value) in (← (← field (α := Json) j "storeClosure").getObj?).toList do
    require ((← storeRoot (FilePath.mk path)).toString == path) "closure key is not a store root"
    let digest ← value.getStr?
    require (validDigest digest) s!"invalid NAR SHA-256 for {path}"
    closure := closure.insert path digest
  let p : Policy := ⟨← decodeTool (← field j "clang"), ← decodeTool (← field j "linker"),
    ← decodeTool (← field j "objdump"), sysroot, plat, runtime, closure⟩
  let linkerName := if expected == .armDarwin then "ld64.lld" else "ld.lld"
  require (p.clang.identity.path.fileName == some "clang" &&
    p.linker.identity.path.fileName == some linkerName &&
    p.objdump.identity.path.fileName == some "llvm-objdump") "invalid native tool basename"
  for path in #[sysroot] ++ p.files.flatMap (fun id => #[id.path, id.resolved]) do
    let root ← storeRoot path
    require (closure.contains root.toString) s!"path outside native policy closure: {path}"
  return p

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

def verifyFiles (p : Policy) : IO Unit := do
  if let .armDarwin sdk := p.platform then
    unless cleanEnvironmentLauncher == some sdk.launcher.path.toString do
      throw (IO.userError s!"native policy launcher differs from configured launcher: {sdk.launcher.path}")
  p.files.forM verifyFile

def environment : Array (String × String) :=
  #[("LC_ALL", "C"), ("TZ", "UTC"), ("SOURCE_DATE_EPOCH", "1"), ("ZERO_AR_DATE", "1")]

def commandContext (cmd : FilePath) (args : Array String) (cwd : Option FilePath) : String :=
  s!"{cmd} {repr args} in {cwd.map FilePath.toString |>.getD "current directory"}"

def processOutput (cmd : FilePath) (args : Array String) (cwd : Option FilePath)
    (env : Array (String × String)) : IO IO.Process.Output :=
  withContext s!"run {commandContext cmd args cwd}" do
    for (key, _) in env do
      if key.isEmpty || key.contains '=' || key.contains (Char.ofNat 0) then
        throw (IO.userError s!"invalid environment key: {repr key}")
    if let some launcher := if env.isEmpty then none else cleanEnvironmentLauncher then
      -- GNU env recognizes assignments after '--' until it sees the command.
      if cmd.toString.contains '=' then
        throw (IO.userError "environment launcher command path contains '='")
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

inductive Input where
  | pinned (file : Identity)
  | local (file : FilePath)
  deriving BEq

def Input.path : Input → FilePath
  | .pinned file => file.path
  | .local file => file

structure Job where
  executable : Tool
  argv : Array String
  env : Array (String × String)
  cwd : FilePath
  outputs : Array FilePath
  orderedInputs : Array Input

def Job.run (job : Job) : IO IO.Process.Output :=
  processOutput job.executable.identity.path job.argv job.cwd job.env

def Job.runChecked (job : Job) : IO String := do
  checkedOutput (commandContext job.executable.identity.path job.argv job.cwd) (← job.run)

private def Policy.codeJob (p : Policy) (lang : String) (cwd input output : FilePath) : Job :=
  let flags := #["--no-default-config", "--target=" ++ p.target.triple,
    "-fintegrated-as", "-nostdinc", "-c", "-O0", "-g0", "-w",
    s!"-ffile-prefix-map={cwd}=.", s!"-fdebug-prefix-map={cwd}=.", "-fdebug-compilation-dir=.",
    "-x", lang]
  ⟨p.clang, flags ++ #[input.toString, "-o", output.toString],
    environment.push ("TMPDIR", cwd.toString), cwd, #[output], #[.local input]⟩

def Policy.compile (p : Policy) := p.codeJob "ir"
def Policy.assemble (p : Policy) := p.codeJob "assembler"

def Policy.link (p : Policy) (cwd : FilePath) (objects : Array FilePath) (output : FilePath) : Job :=
  let objects := objects.map Input.local
  let (flags, inputs) := match p.platform with
    | .x86Linux m | .armLinux m =>
      (#["-static", "--build-id=none"],
        #[Input.pinned m.crt1, .pinned m.crti] ++ objects ++ #[Input.pinned m.libc, Input.pinned m.crtn])
    | .armDarwin sdk =>
      (#["-arch", "arm64", "-platform_version", "macos", macOSDeploymentTarget, macOSDeploymentTarget,
        "-no_uuid", "-adhoc_codesign", "-Z", "-syslibroot", p.sysroot.toString],
        objects.push (.pinned sdk.libSystem))
  ⟨p.linker, flags ++ inputs.map (·.path.toString) ++ #["-o", output.toString],
    environment.push ("TMPDIR", cwd.toString), cwd, #[output], inputs⟩

def Policy.inspect (p : Policy) (cwd image : FilePath) : Job :=
  let (tool, flags) := match p.platform with
    | .x86Linux m | .armLinux m => (m.readelf, #["-l", "-S", "-d", "-W"])
    | .armDarwin _ => (p.objdump, #["--macho", "--private-headers"])
  ⟨tool, flags.push image.toString, environment, cwd, #[], #[.local image]⟩

end Concrete.NativePolicy
