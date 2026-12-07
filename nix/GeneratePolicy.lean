import PolicyGraph

open Lean System Concrete.NativePolicy

private def identityJson (path : FilePath) : IO Json := do
  let i ← identify path
  return Json.mkObj [("path", toJson i.path.toString), ("resolvedPath", toJson i.resolved.toString),
    ("sha256", toJson i.digest)]

private def toolJson (path : FilePath) (revision : String) : IO Json := do
  return Json.mkObj [("file", ← identityJson path), ("revision", toJson revision)]

def main (args : List String) : IO Unit := do
  let [attrsFile, output] := args | throw (IO.userError "expected Nix attributes and output")
  let attrs ← IO.ofExcept (Json.parse (← IO.FS.readFile attrsFile))
  let inputs : Json ← IO.ofExcept (field attrs "nativeInputs")
  let path (key : String) : IO FilePath := return FilePath.mk (← IO.ofExcept (field inputs key))
  let target ← IO.ofExcept (Target.decode (← IO.ofExcept (field attrs "systemName")))
  let graph ← IO.ofExcept (Concrete.PolicyGraph.read attrs "nativeClosure")
  let revision : String ← IO.ofExcept (field inputs "revision")
  let sysroot ← path "sysroot"
  let platform ← if target == .armDarwin then do
    let stubs ← (← Concrete.PolicyGraph.sdkStubs sysroot).mapM identityJson
    pure [("libSystem", ← identityJson (sysroot / "usr/lib/libSystem.tbd")), ("stubs", .arr stubs)]
  else
    pure [("readelf", ← toolJson (← path "readelf") revision),
      ("crt1", ← identityJson (sysroot / "lib/crt1.o")),
      ("crti", ← identityJson (sysroot / "lib/crti.o")),
      ("crtn", ← identityJson (sysroot / "lib/crtn.o")),
      ("libc", ← identityJson (sysroot / "lib/libc.a"))]
  let runtime ← (← Concrete.PolicyGraph.libraries graph).mapM identityJson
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
