import Lean.Data.Json
import Concrete.Artifact.Sha256
import Concrete.Native.Entry

/-!
# The authenticated native tool policy (pure part)

The typed native tool policy that the Nix package generates (`nix/GeneratePolicy.lean`) and
anchors (`PolicyAnchor.lean`): the pinned clang, linker and inspection tools, the target platform's
pinned link inputs and the store closure, each bound to its declared path, resolved path and
SHA-256. The IO half is `Concrete.Native.Process` (loading the anchored bytes, `load`, for both
CLIs, and starting processes), `nix/NativePolicy.lean` for the package's policy tools and
`Concrete.Native.Runner` for the build runner. A `Job` is one typed process invocation: executable identity, literal argv, complete
environment, working directory, ordered inputs and outputs (nix/README.md, "7d.2 runner contract").
-/

open Lean System

namespace Concrete.NativePolicy

/-- Lean 4.35.0 bundles libcrypto objects built for macOS 15.0. `nix/policy-platform.nix`
generates a module that checks its own deployment target against this one. -/
def macOSDeploymentTarget : String := "15.0"

inductive Target where
  | x86Linux | armLinux | armDarwin
  deriving DecidableEq, Repr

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
  deriving DecidableEq, Repr

structure Tool where
  identity : Identity
  revision : String
  deriving DecidableEq, Repr

structure Musl where
  readelf : Tool
  crt1 : Identity
  crti : Identity
  crtn : Identity
  libc : Identity

/-- The freestanding Linux platform's pins (R-0754, round 6): the ELF inspector and the entry object
(`Concrete.NativeEntry`), assembled from the Lean-rendered text, which defines `_start` and the
three symbols the runtime calls. No libc: the link is `-nostdlib`. -/
structure Freestanding where
  readelf : Tool
  entry : Identity

structure DarwinSDK where
  launcher : Identity
  libSystem : Identity
  stubs : Array Identity

/-- A target platform's link profile. `armLinuxFreestanding` is slice 0's checked aarch64-linux
profile (owner decision 2026-12-10, docs/decisions.md#decided-2026-12-10-libc-target); the musl
profiles stay for comparison builds and later hosted slices. -/
inductive Platform where
  | x86Linux (musl : Musl)
  | armLinux (musl : Musl)
  | armLinuxFreestanding (fs : Freestanding)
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
  | .armLinux _ | .armLinuxFreestanding _ => .armLinux
  | .armDarwin _ => .armDarwin

def require (condition : Bool) (message : String) : Except String Unit :=
  unless condition do throw message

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

def digestHex (digest : ByteArray) : String :=
  let hex := "0123456789abcdef".toList.toArray
  String.ofList <| digest.data.toList.flatMap fun b => [hex[b.toNat / 16]!, hex[b.toNat % 16]!]

/-- A hexadecimal digest has no newline. -/
theorem digestHex_oneLine (digest : ByteArray) : 10 ∉ (digestHex digest).toUTF8.data.toList := by
  have digit : ∀ i < 16, 10 ∉ String.utf8EncodeChar ("0123456789abcdef".toList.toArray)[i]! := by decide
  intro mem
  change 10 ∈ (List.utf8Encode _).data.toList at mem
  simp only [List.utf8Encode, List.data_toByteArray, List.mem_flatMap, List.mem_cons, List.not_mem_nil, or_false] at mem
  obtain ⟨c, ⟨b, -, hc⟩, mem⟩ := mem
  have := b.toNat_lt
  rcases hc with rfl | rfl
  · exact digit _ (by omega) mem
  · exact digit _ (by omega) mem

/-- One line of a `sha256sum` inventory: the hexadecimal digest, two spaces, the path and a
newline. The published inventory (`Native.Trace.inventory`) and the detached image certificate's
verifier (`NativeImage.CertificateFile.inventoryLineOf`) render it with this one function. -/
def inventoryLine (digest path : String) : String := s!"{digest}  {path}\n"

/-- The lowercase hexadecimal SHA-256 of `bytes`, with SHA-256's length bound. -/
def hexDigest (bytes : ByteArray) : Option String :=
  (Artifact.Sha256.hashStreaming bytes).map digestHex

theorem hexDigest_of_hash {bytes digest : ByteArray} (h : Artifact.Sha256.hashStreaming bytes = some digest) :
    hexDigest bytes = some (digestHex digest) := by
  simp [hexDigest, h]

/-- The anchor module the policy generator writes beside `tool-policy.json` (`PolicyAnchor.lean`):
the policy's target and the SHA-256 of its exact bytes. The installed CLI compiles this module in
(`nix/PackageCli.lean`); the development CLI reads it from the policy's store object
(`loadFromStore`). One renderer serves the generator, the substitution controls and the parser. -/
def anchorModule (target : Target) (digest : String) : String :=
  s!"def nativePolicyTarget : String := {repr target.name}\ndef nativePolicyDigest : String := {repr digest}\n"

/-- The digest an anchor module records for `target`: `text` must be exactly
`anchorModule target digest` for a lowercase 64-digit hexadecimal `digest`. -/
def anchorDigest (target : Target) (text : String) : Except String String := do
  let head := s!"def nativePolicyTarget : String := {repr target.name}\ndef nativePolicyDigest : String := \""
  require (text.startsWith head) s!"the policy anchor is not a {target.name} anchor"
  let digest := ((text.drop head.length).take 64).toString
  require (validDigest digest && text == anchorModule target digest) "malformed policy anchor"
  return digest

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

/-- The ELF inspector of a Linux platform. -/
def Platform.readelf? : Platform → Option Tool
  | .x86Linux m | .armLinux m => some m.readelf
  | .armLinuxFreestanding fs => some fs.readelf
  | .armDarwin _ => none

def Policy.launcher (p : Policy) : Option Identity :=
  match p.platform with
  | .armDarwin sdk => some sdk.launcher
  | .x86Linux _ | .armLinux _ | .armLinuxFreestanding _ => none

def Policy.files (p : Policy) : Array Identity :=
  #[p.clang.identity, p.linker.identity, p.objdump.identity] ++
  (match p.platform with
  | .x86Linux m | .armLinux m => #[m.readelf.identity, m.crt1, m.crti, m.crtn, m.libc]
  | .armLinuxFreestanding fs => #[fs.readelf.identity, fs.entry]
  | .armDarwin sdk => #[sdk.launcher, sdk.libSystem] ++ sdk.stubs) ++ p.runtimeLibraries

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
  let musl (wrap : Musl → Platform) : Except String Platform := do
    fields platform ["readelf", "crt1", "crti", "crtn", "libc"]
    let m : Musl := ⟨← decodeTool (← field platform "readelf"), ← input "crt1", ← input "crti",
      ← input "crtn", ← input "libc"⟩
    require (m.readelf.identity.path.fileName == some "llvm-readelf") "invalid readelf basename"
    for (entry, basename) in [(m.crt1, "crt1.o"), (m.crti, "crti.o"), (m.crtn, "crtn.o"),
        (m.libc, "libc.a")] do
      require (entry.path == sysroot / "lib" / basename) s!"invalid musl input: {basename}"
    pure (wrap m)
  let plat ← match expected with
    | .armDarwin => do
      fields platform ["launcher", "libSystem", "stubs"]
      let launcher ← input "launcher"
      require (launcher.path.fileName == some "env") "invalid Darwin launcher basename"
      let dylib ← input "libSystem"
      require (dylib.path == sysroot / "usr/lib/libSystem.tbd") "invalid SDK linker input"
      let entries : Array Json ← field platform "stubs"
      let stubs ← entries.mapM decodeIdentity
      let paths := stubs.toList.map (·.path)
      require (paths.eraseDups.length == paths.length) "duplicate SDK reexport path"
      let stubPrefix := (sysroot / "usr/lib").toString ++ "/"
      for stub in stubs do
        require (stub.path.toString.startsWith stubPrefix && stub.path.toString.endsWith ".tbd" &&
          stub.path != dylib.path) s!"invalid SDK stub path {stub.path} for sysroot {sysroot}"
      pure (.armDarwin ⟨launcher, dylib, stubs⟩)
    | .armLinux =>
      if (← platform.getObj?).contains "entry" then do
        -- The freestanding profile: the ELF inspector and the entry object, under the sysroot (the
        -- store root of the platform's link inputs).
        fields platform ["readelf", "entry"]
        let fs : Freestanding := ⟨← decodeTool (← field platform "readelf"), ← input "entry"⟩
        require (fs.readelf.identity.path.fileName == some "llvm-readelf") "invalid readelf basename"
        require (fs.entry.path == sysroot / "lib" / NativeEntry.objectName) "invalid entry object input"
        pure (.armLinuxFreestanding fs)
      else musl .armLinux
    | .x86Linux => musl .x86Linux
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

def environment : Array (String × String) :=
  #[("LC_ALL", "C"), ("TZ", "UTC"), ("SOURCE_DATE_EPOCH", "1"), ("ZERO_AR_DATE", "1")]

/-- One input of a job, in consumption order: a pinned policy file or a path in the stage. -/
inductive Input where
  | pinned (file : Identity)
  | local (file : FilePath)
  deriving DecidableEq, Repr

def Input.path : Input → FilePath
  | .pinned file => file.path
  | .local file => file

/-- The stage path of a stage input. -/
def Input.localPath? : Input → Option FilePath
  | .pinned _ => none
  | .local file => some file

/-- One typed process invocation (nix/README.md, "7d.2 runner contract"). -/
structure Job where
  executable : Tool
  argv : Array String
  env : Array (String × String)
  cwd : FilePath
  outputs : Array FilePath
  orderedInputs : Array Input
  launcher : Option Identity
  deriving DecidableEq, Repr

/-- Explicit executable identities in the authenticated policy. The launcher is
authorized separately and must be the one prescribed for this platform. -/
def Policy.executables (p : Policy) : List Tool :=
  [p.clang, p.linker, p.objdump] ++
    match p.platform with
    | .x86Linux musl | .armLinux musl => [musl.readelf]
    | .armLinuxFreestanding fs => [fs.readelf]
    | .armDarwin _ => []

def Policy.authorizes (p : Policy) (job : Job) : Bool :=
  decide (job.executable ∈ p.executables ∧ job.launcher = p.launcher)

/-- The clang flags of a compile (`lang` `ir`) or an assembly (`assembler`) for `target`, before
the input and output. Shared with the entry object's assembly (`nix/RenderEntry.lean`). -/
def Target.codeFlags (target : Target) (lang : String) : Array String :=
  #["--no-default-config", "--target=" ++ target.triple,
    "-fintegrated-as", "-nostdinc", "-c", "-O0", "-g0", "-w",
    "-fdebug-compilation-dir=.",
    "-x", lang]

def Policy.codeJob (p : Policy) (lang : String) (cwd input output : FilePath) : Job :=
  ⟨p.clang, p.target.codeFlags lang ++ #[input.toString, "-o", output.toString],
    environment.push ("TMPDIR", "."), cwd, #[output], #[.local input], p.launcher⟩

def Policy.compile (p : Policy) := p.codeJob "ir"
def Policy.assemble (p : Policy) := p.codeJob "assembler"

/-- The pinned link inputs around the backend's ordered objects, and the platform's link flags. The
freestanding profile links no library and no start file (`-nostdlib`): the backend's objects, then
the entry object, entered at its `_start`; a symbol none of them defines fails the link. -/
def Policy.linkInputs (p : Policy) (objects : Array FilePath) : Array String × Array Input :=
  let objects := objects.map Input.local
  match p.platform with
  | .x86Linux m | .armLinux m =>
    (#["-static", "--build-id=none"],
      #[Input.pinned m.crt1, .pinned m.crti] ++ objects ++ #[Input.pinned m.libc, Input.pinned m.crtn])
  | .armLinuxFreestanding fs =>
    (#["-static", "--build-id=none", "-nostdlib", "-e", "_start"], objects.push (.pinned fs.entry))
  | .armDarwin sdk =>
    (#["-arch", "arm64", "-platform_version", "macos", macOSDeploymentTarget, macOSDeploymentTarget,
      "-no_uuid", "-adhoc_codesign", "-Z", "-syslibroot", p.sysroot.toString],
      objects.push (.pinned sdk.libSystem))

/-- Implicit Darwin link inputs in linker traversal order. Only the explicit inputs become argv. -/
def Policy.linkReexports (p : Policy) : Array Input :=
  match p.platform with
  | .armDarwin sdk => sdk.stubs.map Input.pinned
  | .x86Linux _ | .armLinux _ | .armLinuxFreestanding _ => #[]

def Policy.link (p : Policy) (cwd : FilePath) (objects : Array FilePath) (output : FilePath) : Job :=
  let (flags, inputs) := p.linkInputs objects
  ⟨p.linker, flags ++ inputs.map (·.path.toString) ++ #["-o", output.toString],
    environment.push ("TMPDIR", "."), cwd, #[output], inputs ++ p.linkReexports, p.launcher⟩

/-- The platform's complete ordered consumption of the backend's objects and policy pins. -/
def Platform.orderedLinkInputs (platform : Platform) (objects : Array FilePath) : Array Input :=
  match platform with
  | .x86Linux m | .armLinux m =>
    #[.pinned m.crt1, .pinned m.crti] ++ objects.map Input.local ++ #[.pinned m.libc, .pinned m.crtn]
  | .armLinuxFreestanding fs => (objects.map Input.local).push (.pinned fs.entry)
  | .armDarwin sdk =>
    (objects.map Input.local).push (.pinned sdk.libSystem) ++ sdk.stubs.map Input.pinned

theorem Policy.link_orderedInputs (p : Policy) (cwd : FilePath) (objects : Array FilePath)
    (output : FilePath) :
    (p.link cwd objects output).orderedInputs = p.platform.orderedLinkInputs objects := by
  rcases p with ⟨_, _, _, _, platform, _, _⟩
  cases platform <;> rfl

theorem Policy.compile_eq (p : Policy) : p.compile = p.codeJob "ir" := rfl

theorem Policy.assemble_eq (p : Policy) : p.assemble = p.codeJob "assembler" := rfl

theorem Policy.codeJob_orderedInputs (p : Policy) (lang : String) (cwd input output : FilePath) :
    (p.codeJob lang cwd input output).orderedInputs = #[.local input] := rfl

theorem Policy.codeJob_outputs (p : Policy) (lang : String) (cwd input output : FilePath) :
    (p.codeJob lang cwd input output).outputs = #[output] := rfl

theorem Policy.link_outputs (p : Policy) (cwd : FilePath) (objects : Array FilePath)
    (output : FilePath) : (p.link cwd objects output).outputs = #[output] := rfl

/-- The stage inputs of a link are exactly the backend's objects, in order. -/
theorem Policy.link_orderedInputs_locals (p : Policy) (cwd : FilePath) (objects : Array FilePath)
    (output : FilePath) :
    (p.link cwd objects output).orderedInputs.toList.filterMap Input.localPath? = objects.toList := by
  rw [p.link_orderedInputs]
  have local_ : Input.localPath? ∘ Input.local = some := rfl
  cases p.platform <;> simp [Platform.orderedLinkInputs, List.filterMap_map,
    local_, List.filterMap_cons, Input.localPath?, Function.comp_def]

def Policy.inspect (p : Policy) (cwd image : FilePath) : Job :=
  let (tool, flags) := match p.platform with
    | .x86Linux m | .armLinux m => (m.readelf, #["-l", "-S", "-d", "-W"])
    | .armLinuxFreestanding fs => (fs.readelf, #["-l", "-S", "-d", "-W"])
    | .armDarwin _ => (p.objdump, #["--macho", "--private-headers"])
  ⟨tool, flags.push image.toString, environment, cwd, #[], #[.local image], p.launcher⟩

/-- The pinned disassembly of an image, the stack analyzer's sole analysis tool (decisions.md,
stack-budget amendment): its product is the process's standard output. -/
def Policy.disassemble (p : Policy) (cwd image : FilePath) : Job :=
  ⟨p.objdump, #["--no-show-raw-insn", "-d", image.toString], environment, cwd, #[], #[.local image], p.launcher⟩

end Concrete.NativePolicy
