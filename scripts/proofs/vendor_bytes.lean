import Concrete.Native.Policy

/-!
# The vendored files still have their recorded and their upstream bytes (ROADMAP R-0754)

`lean --run scripts/proofs/vendor_bytes.lean DIR DECISIONS` checks the vendored directory `DIR`
twice, against two records that change independently.

**Against `DIR/PROVENANCE`**, with Concrete's SHA-256 (`Concrete.Artifact.Sha256`, through
`Concrete.NativePolicy.hexDigest`):

- every row that is not a comment (`#`) or blank is `HEX  PATH`: 64 lowercase hexadecimal digits,
  two spaces, a relative path of non-empty components other than `.` and `..`; no path twice;
- each listed path is a regular file under `DIR` whose SHA-256 is `HEX`;
- `DIR` holds no other file and no symbolic link (`PROVENANCE` and `UPSTREAM` themselves
  excepted), so nothing is added beside the vendored files unnoticed;
- `LICENSE`, the upstream licence text (Apache-2.0, which requires it to travel with the files),
  is among the listed files, so removing it with its row is refused too.

**Against the upstream commit the owner pinned.** `DECISIONS` is `docs/decisions.md`; its owner
decision names the commit, in exactly one place, as ``google-deepmind/code-verification at
`<40 hex digits>` ``. `DIR/UPSTREAM` holds raw git objects, one per row (`<type> <hex content>`,
types `commit` and `tree`; `#` rows are comments). The check computes each object's git id (SHA-1
of `<type> <size>` NUL and the content; `sha1` here, whose FIPS 180 test vectors `--sha1 TEXT`
lets `scripts/proofs/trust_ban.sh` check); refuses a malformed row, a duplicate object and an object the walk
does not use; requires the pinned commit among them; and, for every `PROVENANCE` path `P`, walks
from that commit's tree along `arm64-semantics/P` through tree objects whose ids match and requires
`P`'s git blob id (SHA-1 of `blob <size>` NUL and its bytes) to be the one the last tree records for
it, with a regular-file mode (`100644`). So a PROVENANCE refreshed for changed bytes still fails:
admitting them needs a different pinned commit, which only the owner decision record names.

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

/-! ## SHA-1 (FIPS 180-4), for git object ids -/

private def rotl (x : UInt32) (n : UInt32) : UInt32 := (x <<< n) ||| (x >>> (32 - n))

private def be32 (b : ByteArray) (i : Nat) : UInt32 :=
  (b.get! i).toUInt32 <<< 24 ||| (b.get! (i + 1)).toUInt32 <<< 16 |||
    (b.get! (i + 2)).toUInt32 <<< 8 ||| (b.get! (i + 3)).toUInt32

/-- The message padded to a multiple of 64 bytes: `0x80`, zeros, and the bit length (64-bit, big
endian). -/
private def pad (m : ByteArray) : ByteArray := Id.run do
  let mut b := m.push 0x80
  while b.size % 64 != 56 do b := b.push 0
  let bits := m.size * 8
  for k in [0:8] do b := b.push (UInt8.ofNat (bits / 2 ^ (8 * (7 - k)) % 256))
  return b

/-- The SHA-1 digest of `m`, as 40 lowercase hexadecimal digits. -/
def sha1 (m : ByteArray) : String := Id.run do
  let b := pad m
  let mut h : Array UInt32 := #[0x67452301, 0xEFCDAB89, 0x98BADCFE, 0x10325476, 0xC3D2E1F0]
  for blk in [0:b.size / 64] do
    let mut w : Array UInt32 := (List.range 16).toArray.map fun t => be32 b (64 * blk + 4 * t)
    for t in [16:80] do
      w := w.push (rotl (w[t-3]! ^^^ w[t-8]! ^^^ w[t-14]! ^^^ w[t-16]!) 1)
    let mut a := h[0]!; let mut bb := h[1]!; let mut c := h[2]!; let mut d := h[3]!; let mut e := h[4]!
    for t in [0:80] do
      let (f, k) :=
        if t < 20 then ((bb &&& c) ||| (~~~bb &&& d), (0x5A827999 : UInt32))
        else if t < 40 then (bb ^^^ c ^^^ d, 0x6ED9EBA1)
        else if t < 60 then ((bb &&& c) ||| (bb &&& d) ||| (c &&& d), 0x8F1BBCDC)
        else (bb ^^^ c ^^^ d, 0xCA62C1D6)
      let tmp := rotl a 5 + f + e + k + w[t]!
      e := d; d := c; c := rotl bb 30; bb := a; a := tmp
    h := #[h[0]! + a, h[1]! + bb, h[2]! + c, h[3]! + d, h[4]! + e]
  let hex := "0123456789abcdef".toList.toArray
  return String.ofList <| h.toList.flatMap fun x =>
    (List.range 8).map fun (k : Nat) => hex[((x >>> UInt32.ofNat (4 * (7 - k))) &&& 0xf).toNat]!

/-- The git id of an object of type `kind` with content `body`. -/
def gitId (kind : String) (body : ByteArray) : String :=
  sha1 ((kind ++ " " ++ toString body.size).toUTF8.push 0 ++ body)

/-! ## The upstream objects -/

def hexValue (c : Char) : Option Nat :=
  if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat)
  else if 'a' ≤ c && c ≤ 'f' then some (c.toNat - 'a'.toNat + 10) else none

def unhex (s : String) : Option ByteArray := do
  let cs := s.toList
  unless cs.length % 2 == 0 do none
  let mut out := ByteArray.empty
  for i in [0:cs.length / 2] do
    out := out.push (UInt8.ofNat (16 * (← hexValue cs[2*i]!) + (← hexValue cs[2*i+1]!)))
  return out

/-- A tree's entries: mode, name and the entry's id. -/
def treeEntries (body : ByteArray) : Except String (List (String × String × String)) := do
  let mut i := 0
  let mut out := []
  let hex := "0123456789abcdef".toList.toArray
  while i < body.size do
    let some sp := (List.range (body.size - i)).find? (fun k => body.get! (i + k) == 0x20)
      | throw "tree entry without a mode"
    let some nul := (List.range (body.size - i)).find? (fun k => body.get! (i + k) == 0)
      | throw "tree entry without a name"
    unless sp < nul && i + nul + 21 ≤ body.size do throw "malformed tree entry"
    let some mode := String.fromUTF8? (body.extract i (i + sp)) | throw "tree entry mode is not UTF-8"
    let some name := String.fromUTF8? (body.extract (i + sp + 1) (i + nul))
      | throw "tree entry name is not UTF-8"
    let id := String.ofList <| (List.range 20).flatMap fun k =>
      let b := (body.get! (i + nul + 1 + k)).toNat
      [hex[b / 16]!, hex[b % 16]!]
    out := out ++ [(mode, name, id)]
    i := i + nul + 21
  return out

/-- The pinned commit: the one 40-digit id the decisions record gives as
``google-deepmind/code-verification at `<id>` ``. -/
def pinnedCommit (decisions : String) : Except String String := do
  let marker := "google-deepmind/code-verification at `"
  match decisions.splitOn marker with
  | [_, rest] =>
    let id := (rest.take 40).toString
    unless id.length == 40 && id.toList.all (hexValue · |>.isSome) && (rest.drop 40).startsWith "`" do
      throw "the decisions record's upstream commit is not 40 lowercase hexadecimal digits"
    return id
  | [_] => throw "the decisions record names no upstream commit"
  | _ => throw "the decisions record names the upstream commit more than once"

/-- Check every `PROVENANCE` path against the upstream objects; return the problems. -/
def checkUpstream (objects : List String) (commit : String) (rows : Array (String × String))
    (root : System.FilePath) : IO (Array String) := do
  let mut problems : Array String := #[]
  let mut store : Array (String × String × ByteArray) := #[]
  for line in objects do
    if line.isEmpty || line.startsWith "#" then continue
    match line.splitOn " " with
    | [kind, hex] =>
      match unhex hex with
      | some body =>
        if kind != "commit" && kind != "tree" then problems := problems.push s!"UPSTREAM: object of type {kind}"
        else
          let id := gitId kind body
          if store.any (·.1 == id) then problems := problems.push s!"UPSTREAM: object {id} listed twice"
          else store := store.push (id, kind, body)
      | none => problems := problems.push s!"UPSTREAM: malformed object row of type {kind}"
    | _ => problems := problems.push "UPSTREAM: malformed row"
  let some (_, "commit", cbody) := store.find? (·.1 == commit)
    | return problems.push s!"UPSTREAM: the pinned commit {commit} is not among the objects"
  let mut used : Array String := #[commit]
  let some treeLine := (String.fromUTF8? cbody).bind (·.splitOn "\n" |>.head?)
    | return problems.push "UPSTREAM: the commit is not UTF-8 text"
  unless treeLine.startsWith "tree " && treeLine.length == 45 do
    return problems.push "UPSTREAM: the commit's first line is not its tree"
  let rootTree := (treeLine.drop 5).toString
  for (_, path) in rows do
    let parts := "arm64-semantics" :: path.splitOn "/"
    let mut cur := rootTree
    let mut found : Option (String × String) := none
    let mut failed := false
    for k in [0:parts.length] do
      let some (_, "tree", tbody) := store.find? (·.1 == cur)
        | problems := problems.push s!"{path}: upstream tree {cur} is not among the objects"; failed := true; break
      used := used.push cur
      match treeEntries tbody with
      | .error e => problems := problems.push s!"{path}: upstream tree {cur}: {e}"; failed := true; break
      | .ok es =>
        match es.find? (·.2.1 == parts[k]!) with
        | none => problems := problems.push s!"{path}: upstream has no {parts[k]!}"; failed := true; break
        | some (mode, _, id) =>
          if k + 1 == parts.length then found := some (mode, id) else cur := id
    if failed then continue
    match found with
    | some (mode, id) =>
      let actual := gitId "blob" (← IO.FS.readBinFile (root / path))
      if mode != "100644" then problems := problems.push s!"{path}: upstream mode {mode} is not a regular file"
      else if actual != id then
        problems := problems.push s!"differs from upstream: {path} has git blob {actual}, the pinned commit {id}"
    | none => problems := problems.push s!"{path}: not found upstream"
  for (id, _, _) in store do
    unless used.contains id do problems := problems.push s!"UPSTREAM: object {id} is not on any vendored path"
  return problems

def main (args : List String) : IO UInt32 := do
  if let ["--sha1", text] := args then IO.println (sha1 text.toUTF8); return 0
  let [dir, decisionsPath] := args
    | IO.eprintln "usage: vendor_bytes.lean DIR DECISIONS | --sha1 TEXT"; return 2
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
    if f != "PROVENANCE" && f != "UPSTREAM" && !rows.any (·.2 == f) then problems := problems.push s!"not listed: {f}"
  for (digest, path) in rows do
    if !files.contains path then
      problems := problems.push s!"missing: {path}"
    else
      match hexDigest (← IO.FS.readBinFile (root / path)) with
      | some actual =>
        if actual != digest then problems := problems.push s!"bytes differ: {path} has {actual}, recorded {digest}"
      | none => problems := problems.push s!"too large to hash: {path}"
  if rows.isEmpty then problems := problems.push "PROVENANCE lists no file"
  unless rows.any (·.2 == "LICENSE") do
    problems := problems.push "LICENSE is not listed: the vendored files' licence text must be kept beside them"
  if problems.isEmpty then
    match pinnedCommit (← IO.FS.readFile decisionsPath) with
    | .error e => problems := problems.push s!"{decisionsPath}: {e}"
    | .ok commit =>
      if !files.contains "UPSTREAM" then problems := problems.push "missing: UPSTREAM"
      else problems := problems ++ (← checkUpstream (← IO.FS.lines (root / "UPSTREAM")).toList commit rows root)
  if problems.isEmpty then
    IO.println s!"{dir}: {rows.size} files match PROVENANCE and the upstream commit the decisions record pins, and no other file is present"
    return 0
  for p in problems do IO.println p
  return 1
