import PolicyHarness

open Lean System Concrete.NativePolicy

private def object (j : Json) : IO (Std.TreeMap.Raw String Json) :=
  IO.ofExcept j.getObj?

private def relocate (source target : FilePath) (entry : Json) : IO Json := do
  let fields ← object entry
  let path : String ← IO.ofExcept (field entry "path")
  let sourcePrefix := source.toString ++ "/"
  unless path.startsWith sourcePrefix do throw (IO.userError s!"cannot relocate {path} from {source}")
  let dest := target / (path.drop sourcePrefix.length).toString
  IO.FS.createDirAll (dest.parent.getD target)
  let bytes ← IO.FS.readBinFile (FilePath.mk path)
  IO.FS.writeBinFile dest bytes
  let resolved ← IO.FS.realPath dest
  return .obj ((fields.insert "path" (toJson dest.toString)).insert
    "resolvedPath" (toJson resolved.toString))

private def stage (raw : String) (target : Target) (root install : FilePath) : IO Unit := do
  let json ← IO.ofExcept (Json.parse raw)
  let policy ← IO.ofExcept (decode target raw)
  let relocateTool (role : String) (tool : Json) : IO Json := do
    let toolFields ← object tool
    let entry ← IO.ofExcept (tool.getObjVal? "file")
    let path : String ← IO.ofExcept (field entry "path")
    let source ← IO.ofExcept (storeRoot (FilePath.mk path))
    let file ← relocate source (root / role) entry
    return .obj (toolFields.insert "file" file)
  let mut fields ← object json
  for role in ["clang", "linker", "objdump"] do
    let tool ← relocateTool role (← IO.ofExcept (json.getObjVal? role))
    fields := fields.insert role tool
  let libraries : Array Json ← IO.ofExcept (field json "runtimeLibraries")
  let keyed ← libraries.mapIdxM fun index entry => do
    let path : String ← IO.ofExcept (field entry "path")
    if target == .armDarwin || index == 0 then
      let relocated ← relocate (← IO.ofExcept (storeRoot (FilePath.mk path)))
        (root / "runtime" / toString index) entry
      return (← IO.ofExcept (field (α := String) relocated "path"), relocated)
    else
      return (path, entry)
  fields := fields.insert "runtimeLibraries" (.arr ((keyed.qsort (·.1 < ·.1)).map Prod.snd))
  let platform ← IO.ofExcept (json.getObjVal? "platform")
  let destSysroot := root / "sysroot"
  let mut platformFields ← object platform
  match policy.platform with
  | .x86Linux _ | .armLinux _ =>
    IO.FS.writeFile "staged-launcher" ""
    let readelf ← relocateTool "readelf" (← IO.ofExcept (platform.getObjVal? "readelf"))
    platformFields := platformFields.insert "readelf" readelf
    for role in ["crt1", "crti", "crtn", "libc"] do
      let file ← relocate policy.sysroot destSysroot (← IO.ofExcept (platform.getObjVal? role))
      platformFields := platformFields.insert role file
  | .armLinuxFreestanding _ =>
    IO.FS.writeFile "staged-launcher" ""
    let readelf ← relocateTool "readelf" (← IO.ofExcept (platform.getObjVal? "readelf"))
    platformFields := platformFields.insert "readelf" readelf
    let entry ← relocate policy.sysroot destSysroot (← IO.ofExcept (platform.getObjVal? "entry"))
    platformFields := platformFields.insert "entry" entry
  | .armDarwin _ =>
    let launcher ← IO.ofExcept (platform.getObjVal? "launcher")
    let path : String ← IO.ofExcept (field launcher "path")
    let stagedLauncher ← relocate (← IO.ofExcept (storeRoot (FilePath.mk path)))
      (root / "launcher") launcher
    IO.FS.writeFile "staged-launcher" (← IO.ofExcept (field stagedLauncher "path"))
    let system ← relocate policy.sysroot destSysroot (← IO.ofExcept (platform.getObjVal? "libSystem"))
    let stubs : Array Json ← IO.ofExcept (field platform "stubs")
    let relocated ← stubs.mapM (relocate policy.sysroot destSysroot)
    platformFields := platformFields.insert "launcher" stagedLauncher |>.insert "libSystem" system
      |>.insert "stubs" (.arr relocated)
  let closure ← object (← IO.ofExcept (json.getObjVal? "storeClosure"))
  let outputRoot ← IO.ofExcept (storeRoot root)
  let narArgs := #["--extra-experimental-features", "nix-command", "hash", "path", "--type", "sha256",
    "--base16", outputRoot.toString]
  let nar ← IO.Process.output {
    cmd := "nix"
    args := narArgs
  }
  let digest := (← checkedOutput (commandContext "nix" narArgs none) nar).trimAscii.toString
  unless validDigest digest do
    throw (IO.userError s!"invalid NAR SHA-256 for staged substitution inputs {outputRoot}: {digest}")
  let closure := closure.insert outputRoot.toString (.str digest)
  let raw := (Json.obj (fields.insert "platform" (.obj platformFields) |>.insert
    "storeClosure" (.obj closure) |>.insert "sysroot" (toJson destSysroot.toString))).compress ++ "\n"
  discard (IO.ofExcept (decode target raw))
  IO.FS.createDirAll (install / "share/concrete")
  IO.FS.writeFile (install / "share/concrete/tool-policy.json") raw
  let anchor ← sha256 raw.toUTF8
  IO.FS.writeFile "PolicyAnchor.lean"
    s!"def nativePolicyTarget : String := {repr target.name}\ndef nativePolicyDigest : String := {repr anchor}\n"

private def check (target : Target) (install root : FilePath) : IO Unit := do
  let policyFile := install / "share/concrete/tool-policy.json"
  let raw ← IO.FS.readFile policyFile
  let p ← IO.ofExcept (decode target raw)
  let cli := install / "bin/concrete"
  let run := harnessChild cli #["check-native-policy"] none #[]
  let reject (file : Identity) : IO Unit := do
    let result ← run
    unless result.exitCode == 2 && result.stderr.trimAscii.toString ==
        s!"TOOL-FAILURE: incomplete (check the native tool policy: native tool identity mismatch: {file.path})" do
      throw (IO.userError s!"substitution at {file.path}: {result.exitCode}: {result.stderr}")
  discard (checkedOutput s!"positive substitution control using {cli} and {policyFile}" (← run))
  let files := p.files.filter (fun id => id.path.toString.startsWith (root.toString ++ "/"))
  for file in files do
    let bytes ← IO.FS.readBinFile file.path
    IO.FS.writeBinFile file.path (bytes.push 0)
    reject file
    IO.FS.writeBinFile file.path bytes
  -- A symlink to the same bytes isolates the resolved-path check.
  let retarget (file : Identity) : IO Unit := do
    let moved := file.path.addExtension "original"
    IO.FS.rename file.path moved
    let link ← IO.Process.output { cmd := "ln", args := #["-s", moved.toString, file.path.toString] }
    discard (checkedOutput s!"symlink substitution control for {file.path}, target {moved}" link)
    reject file
    IO.FS.removeFile file.path
    IO.FS.rename moved file.path
  retarget p.clang.identity
  if let .armDarwin sdk := p.platform then retarget sdk.launcher
  IO.println s!"{target.name}: installed verifier rejected {files.size} byte substitutions and checked symlink retargeting"
  IO.FS.removeDirAll root

def main (args : List String) : IO Unit := do
  match args with
  | ["stage", host, policyFile, root, install] =>
    withContext s!"stage {host} substitution inputs in {root} from {policyFile}" do
      stage (← IO.FS.readFile policyFile) (← IO.ofExcept (Target.decode host)) root install
  | ["check", host, root, install] =>
    withContext s!"check {host} substituted policy in {install} against inputs in {root}" do
      check (← IO.ofExcept (Target.decode host)) install root
  | _ => throw (IO.userError "invalid substitution control arguments")
