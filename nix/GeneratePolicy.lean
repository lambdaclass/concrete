import PolicyGraph

open Lean System Concrete.NativePolicy

private def identityJson (path : FilePath) : IO Json := do
  let i ← identify path
  return Json.mkObj [("path", toJson i.path.toString), ("resolvedPath", toJson i.resolved.toString),
    ("sha256", toJson i.digest)]

private def toolJson (path : FilePath) (revision : String) : IO Json := do
  return Json.mkObj [("file", ← identityJson path), ("revision", toJson revision)]

private def run (cmd : FilePath) (args : Array String) : IO String := do
  -- Darwin policy generation runs directly before the launcher is bound.
  let env := if Platform.isOSX then #[] else environment
  checkedOutput (commandContext cmd args none) (← IO.Process.output (dispatchArgs cmd none args none env))

private def linuxLibraries (readelf : FilePath) (tools : Array FilePath) : IO (Array FilePath) := do
  let mut paths : Std.TreeSet String := {}
  for tool in tools do
    let headers ← run readelf #["-l", "-W", tool.toString]
    let marker := "Requesting program interpreter: "
    let [_, entry] := headers.splitOn marker
      | throw (IO.userError s!"expected native ELF interpreter: {tool}")
    let interp := (entry.splitOn "]").head!
    withContext s!"ELF interpreter of {tool}" (discard (IO.ofExcept (storeRoot interp)))
    paths := paths.insert interp
    let listing ← run interp #["--list", tool.toString]
    for line in listing.splitOn "\n" do
      let text := line.trimAscii.toString
      if text.isEmpty || text.startsWith "linux-vdso.so.1 (" then continue
      let resolved := ((text.splitOn " => ").getLast!.splitOn " (").head!
      withContext s!"ELF dependency of {tool}" (discard (IO.ofExcept (storeRoot resolved)))
      paths := paths.insert resolved
  return paths.toArray.map FilePath.mk

private def darwinLibraries (objdump : FilePath) (tools : Array FilePath) : IO (Array FilePath) := do
  let mut paths : Std.TreeSet String := {}
  let mut queue := tools
  let mut index := 0
  while index < queue.size do
    let file := queue[index]!
    index := index + 1
    let output ← run objdump #["--macho", "--dylibs-used", file.toString]
    for line in (output.splitOn "\n").drop 1 do
      let text := line.trimAscii.toString
      if text.isEmpty then continue
      let [path, _] := text.splitOn " (compatibility version "
        | throw (IO.userError s!"invalid Mach-O dependency listing for {file}: {text}")
      if path.startsWith "/usr/lib/" || path.startsWith "/System/Library/Frameworks/" then continue
      withContext s!"Mach-O dependency of {file}" (discard (IO.ofExcept (storeRoot path)))
      if paths.contains path then continue
      paths := paths.insert path
      queue := queue.push path
  return paths.toArray.map FilePath.mk

private def sdkInputs (linker sdk : FilePath) : IO (Array FilePath) := do
  let libSystem := sdk / "usr/lib/libSystem.tbd"
  let trace ← run linker #["-dylib", "-arch", "arm64", "-platform_version", "macos",
    macOSDeploymentTarget, macOSDeploymentTarget,
    "-Z", "-syslibroot", sdk.toString, "-t", libSystem.toString, "-o", "sdk.dylib"]
  let mut inputs := #[]
  for line in trace.splitOn "\n" do
    if line.isEmpty then continue
    let [path, _] := line.splitOn "(" | throw (IO.userError s!"invalid SDK link trace for {libSystem}: {line}")
    unless path.startsWith (sdk.toString ++ "/usr/lib/") && path.endsWith ".tbd" do
      throw (IO.userError s!"SDK link for {libSystem} opened unexpected input {path}")
    inputs := inputs.push (FilePath.mk path)
  unless inputs[0]? == some libSystem && inputs.size > 1 do
    throw (IO.userError s!"SDK link did not resolve reexports of {libSystem}")
  return inputs.extract 1 inputs.size

private def generate (attrsFile output : String) : IO Unit := do
  let attrs ← IO.ofExcept (Json.parse (← IO.FS.readFile attrsFile))
  let inputs : Json ← IO.ofExcept (field attrs "nativeInputs")
  let path (key : String) : IO FilePath := return FilePath.mk (← IO.ofExcept (field inputs key))
  let target ← IO.ofExcept (Target.decode (← IO.ofExcept (field attrs "systemName")))
  let graph ← IO.ofExcept (Concrete.PolicyGraph.read attrs "nativeClosure")
  let revision : String ← IO.ofExcept (field inputs "revision")
  let sysroot ← path "sysroot"
  let freestanding := (inputs.getObjVal? "entry").toOption.isSome
  let platform ← if target == .armDarwin then do
    let stubs ← (← sdkInputs (← path "linker") sysroot).mapM identityJson
    pure [("launcher", ← identityJson (← path "launcher")), ("libSystem", ← identityJson (sysroot / "usr/lib/libSystem.tbd")), ("stubs", .arr stubs)]
  else if freestanding then do
    -- The freestanding profile (R-0754): the entry object `render-entry` assembled, no libc.
    let entry ← path "entry"
    unless entry == sysroot / "lib" / Concrete.NativeEntry.objectName do
      throw (IO.userError s!"entry object {entry} is not under the sysroot {sysroot}")
    pure [("readelf", ← toolJson (← path "readelf") revision), ("entry", ← identityJson entry)]
  else
    pure [("readelf", ← toolJson (← path "readelf") revision),
      ("crt1", ← identityJson (sysroot / "lib/crt1.o")),
      ("crti", ← identityJson (sysroot / "lib/crti.o")),
      ("crtn", ← identityJson (sysroot / "lib/crtn.o")),
      ("libc", ← identityJson (sysroot / "lib/libc.a"))]
  let tools := #[← path "clang", ← path "linker", ← path "objdump"]
  let libraries ← if target == .armDarwin then darwinLibraries (← path "objdump") (tools.push (← path "launcher")) else do
    let readelf ← path "readelf"
    linuxLibraries readelf (tools.push readelf)
  let runtime ← libraries.mapM identityJson
  let json := Json.mkObj [
    ("schemaVersion", toJson (2 : Nat)), ("target", toJson target.name),
    ("clang", ← toolJson (← path "clang") revision),
    ("linker", ← toolJson (← path "linker") revision),
    ("objdump", ← toolJson (← path "objdump") revision),
    ("sysroot", toJson sysroot.toString), ("platform", Json.mkObj platform),
    ("runtimeLibraries", .arr runtime),
    ("storeClosure", Json.mkObj (graph.toList.map fun (k, v) => (k, toJson v)))]
  let raw := json.compress ++ "\n"
  let anchor ← sha256 raw.toUTF8
  IO.FS.createDirAll output
  IO.FS.writeFile (FilePath.mk output / "tool-policy.json") raw
  IO.FS.writeFile (FilePath.mk output / "PolicyAnchor.lean")
    s!"def nativePolicyTarget : String := {repr target.name}\ndef nativePolicyDigest : String := {repr anchor}\n"

def main (args : List String) : IO Unit := do
  let [attrsFile, output] := args
    | throw (IO.userError "usage: generate-policy NIX_ATTRIBUTES OUTPUT")
  withContext s!"generate native policy in {output} from Nix attributes {attrsFile}"
    (generate attrsFile output)
