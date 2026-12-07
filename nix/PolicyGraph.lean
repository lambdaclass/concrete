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
    let digest ← (field entry "narHash" >>= narDigest).mapError (fun err => s!"{key} entry {path}: {err}")
    result := result.insert path digest
  return result

end Concrete.PolicyGraph
