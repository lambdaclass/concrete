import Lean.Environment
import Lean.Util.Path
import Concrete.Native.Receipt
import Concrete.Native.Process

/-!
# The library `concrete verify` imports, and its identity (R-0743 step 7d.4)

`concrete verify` has the Lean kernel check its term in an environment imported from `.olean`
files (`Concrete.Native.VerifyCommand`). The executable does not contain those declarations, so a
receipt naming only the executable would not name what the kernel checked against: the default
`lake build` can refresh the library without relinking `concrete`. This module names the library.

* **Where it is** (`searchPath`): the `.olean` files of the Lake build the executable belongs to
  (`.lake/build/lib/lean` beside `.lake/build/bin`), each package's beside it, in name order, and
  the toolchain's (`sysroot`). Nothing is taken from `LEAN_PATH`, and no process is started: the
  toolchain is `LEAN_SYSROOT`, or else the prefix of the `lean` executable the `PATH` names, found
  by reading directories.
* **What it is** (`manifest`): every module of the import closure of `root`, the module the
  verifier imports, in name order, with the SHA-256 of each `.olean` part the importer reads
  (`.olean`, and `.olean.server` and `.olean.private` where present), one line each.
* **Its identity** (`environment`): `Receipt.environment` of the executable's bytes and the
  manifest, so a receipt's specification digest is the digest of the manifest of the library its
  verifier imports. `concrete build` records it (`Main.lean`), and `concrete verify` computes it of
  the files it then imports and hands it to the kernel term, which refuses a receipt that records
  another (`Replay.IdentityChecks`).

That the manifest's files are the ones the importer then reads is the file-reading clause of
`P_lean_runtime` (a file replaced between the two reads is not detected).
-/

open System Lean

namespace Concrete.Native.Library

open NativePolicy

/-- The module `concrete verify` imports: the term and everything it depends on. -/
def root : Name := `Concrete.Native.Verify

/-- The `.olean` parts the importer reads, by suffix of the module's `.olean` path. -/
def parts : List String := ["", ".server", ".private"]

/-- The toolchain's prefix: `LEAN_SYSROOT`, or else the prefix of the first `lean` executable on
the `PATH` (its resolved path's grandparent). Read from the file system, with no process. -/
def sysroot : IO FilePath := do
  if let some root ← IO.getEnv "LEAN_SYSROOT" then return root
  let path := (← IO.getEnv "PATH").getD ""
  for dir in SearchPath.parse path do
    let candidate := dir / "lean"
    if ← candidate.pathExists then
      if let some root := (← IO.FS.realPath candidate).parent >>= (·.parent) then
        return root
  throw (IO.userError "cannot locate the Lean toolchain: LEAN_SYSROOT is unset and no lean is on PATH")

/-- The search path of the library: the executable's Lake build, its packages in name order, and
the toolchain. -/
def searchPath : IO System.SearchPath := do
  let exe ← IO.FS.realPath (← IO.appPath)
  let some build := exe.parent >>= (·.parent)
    | throw (IO.userError "cannot locate the compiler's build directory")
  let mut packages : Array FilePath := #[]
  if let some lake := build.parent then
    let dir := lake / "packages"
    if ← dir.isDir then
      for entry in (← dir.readDir).qsort (·.fileName < ·.fileName) do
        let lib := entry.path / ".lake" / "build" / "lib" / "lean"
        if ← lib.isDir then packages := packages.push lib
  return [build / "lib" / "lean"] ++ packages.toList ++ [(← sysroot) / "lib" / "lean"]

/-- Set the importer's search path to `searchPath`. -/
def install : IO Unit := do
  searchPathRef.set (← searchPath)

/-- The import closure of `root` on the installed search path, in name order. Each module's header
is read with `readModuleData`; its region stays mapped until the process exits (releasing it,
`CompactedRegion.free`, is unsafe, which the trust ban excludes). -/
def closure : IO (Array Name) := do
  let mut seen : NameSet := {}
  let mut pending : Array Name := #[root]
  while h : pending.size > 0 do
    let name := pending[pending.size - 1]
    pending := pending.pop
    if seen.contains name then continue
    seen := seen.insert name
    let (data, _) ← readModuleData (← findOLean name)
    for i in data.imports do
      unless seen.contains i.module do pending := pending.push i.module
  return seen.toArray.qsort (·.toString < ·.toString)

/-- The number of tasks `manifest` hashes files in. -/
def hashTasks : Nat := 4

/-- The manifest of the installed library: one line `MODULE PART SHA256` for each `.olean` part of
each module of the closure, in order (`PART` is `olean`, `olean.server` or `olean.private`). The
files are hashed in `hashTasks` tasks; the lines keep the closure's order. -/
def manifest : IO ByteArray := do
  let mut files : Array (Name × String × FilePath) := #[]
  for name in ← closure do
    let olean ← findOLean name
    for part in parts do
      let file : FilePath := olean.toString ++ part
      if part.isEmpty || (← file.pathExists) then
        files := files.push (name, s!"olean{part}", file)
  let hashOne (entry : Name × String × FilePath) : IO String := do
    let (name, part, file) := entry
    let (_, digest) ← readWithDigest file false
    let some hex := digest | throw (IO.userError s!"{file} is outside SHA-256's domain")
    return s!"{name} {part} {hex}\n"
  let share := (files.size + hashTasks - 1) / hashTasks
  let tasks ← (List.range hashTasks).mapM fun k =>
    IO.asTask (prio := .dedicated) ((files.extract (k * share) ((k + 1) * share)).mapM hashOne)
  let mut lines := ""
  for task in tasks do
    for line in ← IO.ofExcept task.get do
      lines := lines ++ line
  return lines.toUTF8

/-- The replay environment of the running executable and its library (`Receipt.environment` of
the executable's bytes and `manifest`), with the importer's search path installed. -/
def environment : ExceptT Refusal IO Evidence.Replay.Environment := do
  let (exe, library) ← Driver.toolIO "read the concrete executable and its library" do
    install
    return (← IO.FS.readBinFile (← IO.appPath), ← manifest)
  let some env := Receipt.environment exe library
    | throw (Refusal.toolFailure "the concrete executable or its library is outside SHA-256's domain")
  return env

end Concrete.Native.Library
