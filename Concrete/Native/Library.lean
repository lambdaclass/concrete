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
* **What it is** (`walk`): every module of the import closure of `root`, the module the verifier
  imports, in name order, with the SHA-256 of each file of the module the importer can read
  (`parts`: `.olean`, `.olean.server`, `.olean.private`, `.ir.sig` and `.ir`, where present), one
  line each. Each file is read once; its digest is of the bytes read.
* **Its identity** (`environment`): `Receipt.environment` of the executable's bytes and the
  manifest, so a receipt's specification digest is the digest of the manifest of the library its
  verifier imports. `concrete build` records it of the library in place (`Native.DevCli`).
* **The copy the kernel's environment is imported from** (`snapshot`, `importSnapshot`):
  `concrete verify` copies every file of the manifest, as it reads and hashes it, into a fresh
  directory only its user can open (`IO.FS.createTempDir`), and then imports from that directory
  alone. The bytes the manifest names are the bytes imported: a library file replaced after it was
  read changes neither the identity nor the environment (`scripts/checks/compiler/verify_controls.lean`,
  the snapshot control). A module's imports are read from its copy, so the closure is the copies'
  closure; the import's module set must be the manifest's (`importSnapshot`).

That the importer reads the files of its search path, and that nothing but this process writes the
snapshot directory, is the file-reading clause of `P_lean_runtime`.
-/

open System Lean

namespace Concrete.Native.Library

open NativePolicy

/-- The module `concrete verify` imports: the terms of a publication and of its LCB image, and
everything they depend on. -/
def root : Name := `Concrete.Native.VerifyLcbImage

/-- The files of a module the importer can read, by extension of the module's path
(`readModuleDataPartsOfMod`, `readIRPartsOfMod` of `Lean.Environment`). The `.olean` is required;
the others are read where present. -/
def parts : List String := ["olean", "olean.server", "olean.private", "ir.sig", "ir"]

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

/-- One module read from the search path `path`: each of its `parts` present, read once and hashed,
and, when `into` is a directory, written there under the module's path. The manifest lines of the
module, and the `.olean` its imports are to be read from (the copy when there is one). -/
def readModule (path : Lean.SearchPath) (into : Option FilePath) (name : Name) :
    IO (Array String × FilePath) := do
  let some olean ← path.findWithExt "olean" name
    | throw (IO.userError s!"unknown module {name}")
  let mut lines := #[]
  for part in parts do
    let file := olean.withExtension part
    if part == "olean" || (← file.pathExists) then
      let (bytes, digest) ← readWithDigest file into.isSome
      let some hex := digest | throw (IO.userError s!"{file} is outside SHA-256's domain")
      if let some dir := into then
        let copy := modToFilePath dir name part
        if let some parent := copy.parent then IO.FS.createDirAll parent
        IO.FS.writeBinFile copy bytes
      lines := lines.push s!"{name} {part} {hex}\n"
  return (lines, match into with
    | some dir => modToFilePath dir name "olean"
    | none => olean)

/-- The number of tasks `walk` reads modules in. -/
def readTasks : Nat := 4

/-- **The manifest of a library** on the search path `path`: the import closure of `root`, each
module read by `readModule` (copied into `into` when given), level by level, a level's modules in
`readTasks` tasks; each module's imports are read from the file `readModule` names (with
`readModuleData`, whose region stays mapped until the process exits: releasing it,
`CompactedRegion.free`, is unsafe, which the trust ban excludes). The lines are in the module
names' order, each module's in `parts` order; with them, the closure's modules in that order. -/
def walk (path : Lean.SearchPath) (root : Name) (into : Option FilePath) : IO (Array Name × ByteArray) := do
  let mut seen : NameSet := {}
  let mut level : Array Name := #[root]
  let mut modules : Array (Name × Array String) := #[]
  while !level.isEmpty do
    let fresh := level.foldl (init := (#[], seen)) fun (fresh, seen) name =>
      if seen.contains name then (fresh, seen) else (fresh.push name, seen.insert name)
    seen := fresh.2
    let names := fresh.1
    let share := (names.size + readTasks - 1) / readTasks
    let tasks ← (List.range readTasks).mapM fun k =>
      IO.asTask (prio := .dedicated) ((names.extract (k * share) ((k + 1) * share)).mapM
        fun name => do return (name, ← readModule path into name))
    let mut next := #[]
    for task in tasks do
      for (name, lines, olean) in ← IO.ofExcept task.get do
        modules := modules.push (name, lines)
        let (data, _) ← readModuleData olean
        for i in data.imports do
          unless seen.contains i.module do next := next.push i.module
    level := next
  let sorted := modules.qsort (·.1.toString < ·.1.toString)
  let mut out := ""
  for (_, lines) in sorted do
    for line in lines do out := out ++ line
  return (sorted.map (·.1), out.toUTF8)

/-- The replay environment of the executable whose bytes are `exe` and of the library whose
manifest is `manifest` (`Receipt.environment`). -/
def identity (exe manifest : ByteArray) : ExceptT Refusal IO Evidence.Replay.Environment := do
  let some env := Receipt.environment exe manifest
    | throw (Refusal.toolFailure "the concrete executable or its library is outside SHA-256's domain")
  return env

/-- The replay environment of the running executable and its library in place (`concrete build`). -/
def environment : ExceptT Refusal IO Evidence.Replay.Environment := do
  let (exe, manifest) ← Driver.toolIO "read the concrete executable and its library" do
    return (← IO.FS.readBinFile (← IO.appPath), (← walk (← searchPath) root none).2)
  identity exe manifest

/-- A private copy of a library: the directory holding it, its root module, the closure's modules
and its manifest (`walk`). -/
structure Snapshot where
  dir : FilePath
  root : Name
  modules : Array Name
  manifest : ByteArray

/-- Copy the import closure of `root` on `path` into a fresh directory only this user can open
(`walk`). The directory is removed when the copy fails; otherwise the caller removes it. -/
def snapshot (path : Lean.SearchPath) (root : Name := root) : IO Snapshot := do
  let dir ← IO.FS.createTempDir
  try
    let (modules, manifest) ← walk path root (some dir)
    return ⟨dir, root, modules, manifest⟩
  catch e =>
    IO.FS.removeDirAll dir
    throw e

/-- `finalizeImport` without loading environment extensions: no imported `[init]` declaration runs.
Its own declaration, so that the process-start audit sees the literal `false` at the call
(`scripts/checks/compiler/spawn-audit`, `mayLoadExtensions`). -/
@[noinline] def finalizeWithoutExtensions (state : ImportState) (imports : Array Import) :
    IO Environment :=
  finalizeImport state imports {} (leakEnv := false) (loadExts := false)

/-- Import the snapshot's root from the snapshot alone (its directory the only search path):
`importModules` without plugins and without loading environment extensions, written out
(`importModulesCore`, `finalizeImport`) so that no dynamic library loading is reachable from the
verifier (the process-start audit, `scripts/checks/compiler/spawn-audit`). The imported modules
must be the snapshot's. -/
def importSnapshot (s : Snapshot) : IO Environment := do
  searchPathRef.set [s.dir]
  let imports := #[{ module := s.root : Import }]
  let env ← withImporting do
    let (_, state) ← (importModulesCore imports).run
    finalizeWithoutExtensions state imports
  unless env.header.moduleNames.qsort (·.toString < ·.toString) == s.modules do
    throw (IO.userError "the imported modules are not the copied library's")
  return env

end Concrete.Native.Library
