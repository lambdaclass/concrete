import Concrete.Native.Policy

/-!
# The vendored files still have their recorded bytes (ROADMAP R-0754)

`lean --run scripts/proofs/vendor_bytes.lean DIR` reads `DIR/PROVENANCE` and checks, with
Concrete's SHA-256 (`Concrete.Artifact.Sha256`, through `Concrete.NativePolicy.hexDigest`):

- every row that is not a comment (`#`) or blank is `HEX  PATH`: 64 lowercase hexadecimal digits,
  two spaces, a relative path of non-empty components other than `.` and `..`; no path twice;
- each listed path is a regular file under `DIR` whose SHA-256 is `HEX`;
- `DIR` holds no other file and no symbolic link (`PROVENANCE` itself excepted), so nothing is
  added beside the vendored files unnoticed.

Exit 0 and one summary line when all hold; otherwise exit 1 and one line per problem.
`scripts/proofs/trust_ban.sh` runs it on `vendor/deepmind-arm64` and on mutated copies (negative
controls). It reads files only; it never writes.
-/

open System Concrete.NativePolicy

def parseRow (line : String) : Except String (String × String) := do
  let digest := (line.take 64).toString
  let rest := (line.drop 64).toString
  unless validDigest digest && rest.startsWith "  " do
    throw s!"malformed row: {line}"
  let path := (rest.drop 2).toString
  let parts := path.splitOn "/"
  unless !path.isEmpty && parts.all (fun p => !p.isEmpty && p != "." && p != "..") &&
      path.toList.all (fun c => c != '\\' && c.toNat ≥ 0x20 && c.toNat != 0x7f) do
    throw s!"invalid path in row: {line}"
  return (digest, path)

partial def listFiles (root : FilePath) (rel : String) : IO (Array String × Array String) := do
  let mut files := #[]
  let mut bad := #[]
  let dir := if rel.isEmpty then root else root / rel
  for e in ← dir.readDir do
    let r := if rel.isEmpty then e.fileName else rel ++ "/" ++ e.fileName
    let md ← e.path.symlinkMetadata
    match md.type with
    | .dir =>
      let (f, b) ← listFiles root r
      files := files ++ f; bad := bad ++ b
    | .file => files := files.push r
    | _ => bad := bad.push r
  return (files, bad)

def main (args : List String) : IO UInt32 := do
  let [dir] := args | IO.eprintln "usage: vendor_bytes.lean DIR"; return 2
  let root : FilePath := dir
  let mut problems : Array String := #[]
  let mut rows : Array (String × String) := #[]
  for line in (← IO.FS.lines (root / "PROVENANCE")) do
    if line.isEmpty || line.startsWith "#" then continue
    match parseRow line with
    | .ok row =>
      if rows.any (·.2 == row.2) then problems := problems.push s!"listed twice: {row.2}"
      else rows := rows.push row
    | .error e => problems := problems.push e
  let (files, bad) ← listFiles root ""
  for b in bad do problems := problems.push s!"not a regular file or directory: {b}"
  for f in files do
    if f != "PROVENANCE" && !rows.any (·.2 == f) then problems := problems.push s!"not listed: {f}"
  for (digest, path) in rows do
    if !files.contains path then
      problems := problems.push s!"missing: {path}"
    else
      match hexDigest (← IO.FS.readBinFile (root / path)) with
      | some actual =>
        if actual != digest then problems := problems.push s!"bytes differ: {path} has {actual}, recorded {digest}"
      | none => problems := problems.push s!"too large to hash: {path}"
  if rows.isEmpty then problems := problems.push "PROVENANCE lists no file"
  if problems.isEmpty then
    IO.println s!"{dir}: {rows.size} files match PROVENANCE, and no other file is present"
    return 0
  for p in problems do IO.println p
  return 1
