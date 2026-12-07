import NativePolicy

open Lean System Concrete.NativePolicy

namespace Concrete.PolicyGraph

private def narDigest (raw : String) : Except String String := do
  let digits := "0123456789abcdfghijklmnpqrsvwxyz".toList.toArray
  let chars := (raw.drop 7).toString.toList.toArray.reverse
  require (raw.startsWith "sha256:" && chars.size == 52) "invalid Nix reference graph NAR hash"
  let mut bytes : Array Nat := Array.replicate 32 0
  for i in [:chars.size] do
    let some v := digits.findIdx? (· == chars[i]!) | throw "invalid Nix base32 digit"
    let offset := i * 5
    let index := offset / 8
    let value := v <<< (offset % 8)
    bytes := bytes.set! index (bytes[index]! ||| (value &&& 255))
    if index + 1 < bytes.size then
      bytes := bytes.set! (index + 1) (bytes[index + 1]! ||| (value >>> 8))
    else
      require (value < 256) "noncanonical Nix base32"
  let hex := "0123456789abcdef".toList.toArray
  return String.ofList <| bytes.toList.flatMap fun b => [hex[b / 16]!, hex[b % 16]!]

def read (attrs : Json) (key : String) : Except String (Std.TreeMap String String) := do
  let mut result : Std.TreeMap String String := {}
  for entry in (← field (α := Array Json) attrs key) do
    let path : String ← field entry "path"
    require ((← storeRoot (FilePath.mk path)).toString == path && !result.contains path)
      s!"invalid or duplicate Nix reference graph root: {path}"
    result := result.insert path (← narDigest (← field entry "narHash"))
  return result

/-- Include the real shared-library files from the native graph. A library's containing NAR
    additionally binds the loader aliases, search layout and other files in the output. -/
def libraries (closure : Std.TreeMap String String) : IO (Array FilePath) := do
  let mut paths : Std.TreeSet String := {}
  for (root, _) in closure.toList do
    for subdir in ["lib", "lib64"] do
      let lib := FilePath.mk root / subdir
      if ← lib.isDir then
        for entry in (← lib.readDir) do
          let name := entry.fileName
          if name.endsWith ".dylib" || name.endsWith ".so" || (name.splitOn ".so.").length > 1 then
            let path ← IO.FS.realPath entry.path
            if (← path.metadata).type == .file then
              paths := paths.insert path.toString
  return paths.toArray.map FilePath.mk

/-- SDK stubs under the only library search tree available to the link. Include aliases
    because ld64 resolves reexports by install name. The explicit umbrella stub has its own role. -/
def sdkStubs (sysroot : FilePath) : IO (Array FilePath) := do
  let dir := sysroot / "usr/lib"
  let entries ← dir.walkDir fun path => pure (path.toString.startsWith dir.toString)
  return (entries.filter fun path =>
    path.toString.endsWith ".tbd" && path != dir / "libSystem.tbd").qsort
      (fun x y => x.toString < y.toString)

end Concrete.PolicyGraph
