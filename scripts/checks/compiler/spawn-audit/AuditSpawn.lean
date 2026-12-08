import Lean
import Lean.Compiler.IR.EmitUtil
import SpawnAudit.RuntimePrimitives
import SpawnAudit.Link

open Lean System

namespace ConcreteAudit

private def modulePath (name : Name) : String :=
  "/".intercalate (name.components.map toString)

private def objectPath (name : Name) (olean : FilePath) : Except String FilePath := do
  let suffix := "/lib/lean/" ++ modulePath name ++ ".olean"
  unless olean.toString.endsWith suffix do
    throw s!"unexpected artifact for {name}: {olean}"
  return ⟨(olean.toString.dropEnd suffix.length).toString ++
    "/ir/" ++ modulePath name ++ ".c.o.export"⟩

private def declsFor (env : Environment) (idx : ModuleIdx) : Array IR.Decl :=
  let full := IR.declMapExt.getModuleIREntries env idx
  if full.isEmpty then IR.declMapExt.getModuleEntries env idx (level := .private) else full

-- IR references are after implemented_by, csimp (including local rules), lowering of
-- partial definitions, and boxing. The producer's collector includes both fap and pap.
private def edges (env : Environment) (decl : IR.Decl) : Array Name :=
  (IR.CollectUsedDecls.collectDecl decl |>.run env).run {} |>.2.order

private def foreign (env : Environment) (decl : IR.Decl) : Option (List ExternEntry) :=
  (getExternAttrData? env decl.name).map (·.entries) <|>
    decl.casesOn (fun _ _ _ _ _ => none) (fun _ _ _ data => some data.entries)

private def dispatch : Name := `Concrete.NativePolicy.AuthorizedJob.start
private def output : Name := `IO.Process.output
private def spawn : Name := `IO.Process.spawn

/-- ReduceArity's worker is pinned to the compiler's exact name and must be reached directly
by the source declaration. A user declaration cannot supply the generated worker. -/
private def dispatchWorker (env : Environment) (decls : NameMap IR.Decl) : Except String Name := do
  let worker := dispatch ++ `_redArg
  let some parent := decls.find? dispatch | throw "missing AuthorizedJob.start"
  let some child := decls.find? worker | throw "missing AuthorizedJob.start compiler worker"
  let some owner := env.getModuleIdx? `Concrete.Native.Process
    | throw "missing compiled dispatch module"
  unless !env.contains worker && env.getModuleIdxFor? worker == some owner &&
      env.getModuleIdxFor? dispatch == some owner &&
      (edges env parent).contains worker && (foreign env child).isNone do
    throw "unexpected AuthorizedJob.start compiler worker shape"
  return worker

private def isProcessSymbol (symbol : String) : Bool :=
  ["lean_io_process_spawn", "lean_io_process_output", "lean_io_process_run",
    "fork", "vfork", "clone", "clone3", "posix_spawn", "posix_spawnp",
    "system", "popen", "execve", "execv", "execvp", "execvpe", "execl", "execlp", "execle"].contains symbol

private def isLoaderSymbol (symbol : String) : Bool :=
  ["lean_dynlib_load", "lean_load_dynlib", "lean_load_plugin", "dlopen", "dlmopen",
    "dlsym", "LoadLibraryA", "LoadLibraryW", "GetProcAddress"].contains symbol

private def checkForeign (allowlist : NameMap (List ExternEntry)) (name : Name)
    (entries : List ExternEntry) : Except String Unit := do
  for entry in entries do
    match entry with
    | .standard _ symbol =>
      if isLoaderSymbol symbol then throw s!"dynamic loading at {name}: {symbol}"
      if isProcessSymbol symbol && name != spawn then
        throw s!"unauthorized process creation at {name}: {symbol}"
    | _ => pure ()
  unless allowlist.find? name == some entries do
    throw s!"unlisted runtime primitive {name}: {entries.map (fun e => match e with | .standard _ s => s | _ => "unsupported")}"

/-- Walk project bodies and only the referenced portion of the trusted sysroot archives.
The latter contain Lean tools and runtime services outside the executable's own code. -/
private def walk (env : Environment) (decls : NameMap IR.Decl) (worker : Name)
    (roots : Array Name) (allowlist := permittedRuntimePrimitives) :
    Except String (NameSet × Bool) := do
  let mut pending := roots
  let mut seen : NameSet := {}
  let mut inventory : NameSet := {}
  let mut reachedDispatch := false
  while let some name := pending.back? do
    pending := pending.pop
    if seen.contains name then continue
    seen := seen.insert name
    let some decl := decls.find? name | throw s!"unresolved compiled declaration {name}"
    if let some data := foreign env decl then
      checkForeign allowlist name data
      inventory := inventory.insert name
    else
      for target in edges env decl do
        if target == output && name != worker then
          throw s!"unauthorized process creation: {name} references {target}"
        if target == spawn && name != output then
          throw s!"unauthorized process creation: {name} references {target}"
        if name == worker && target == output then reachedDispatch := true
        pending := pending.push target
  return (inventory, reachedDispatch && seen.contains spawn)

private def registeredInitRoots (env : Environment) (idx : ModuleIdx) (decls : Array IR.Decl) :
    Except String (Array Name) := do
  let names := decls.foldl (fun (names : NameSet) d => names.insert d.name) {}
  let mut roots := #[]
  let regularIR := regularInitAttr.ext.getModuleIREntries env idx
  let regular := if regularIR.isEmpty then
      regularInitAttr.ext.getModuleEntries env idx (level := .private)
    else regularIR
  let builtin := builtinInitAttr.ext.getModuleEntries env idx (level := .private)
  for entries in [regular, builtin] do
    for (name, initializer) in entries do
      let target := if initializer.isAnonymous then name else initializer
      unless names.contains name && names.contains target do
        throw s!"missing initializer declaration {name} → {target}"
      roots := roots.push target
  return roots

-- Zero-argument bodies include the values evaluated by the module initializer.
-- This deliberately includes static and lazy closed values, whose emitter-only
-- classification is not serialized in the compiled environment.
private def valueInitRoots (env : Environment) (decls : Array IR.Decl) : Array Name :=
  decls.foldl (fun roots d =>
    if d.params.isEmpty && (foreign env d).isNone
      then roots.push d.name else roots) #[]

private def initRoots (env : Environment) (idx : ModuleIdx) (decls : Array IR.Decl) :
    Except String (Array Name) := do
  return (← registeredInitRoots env idx decls) ++ valueInitRoots env decls

private def checkMain (env : Environment) (moduleName : Name) : Except String Unit := do
  let owner := (env.getModuleIdxFor? `main).bind (fun idx => env.allImportedModuleNames[idx.toNat]?)
  unless owner == some moduleName do throw s!"{moduleName} does not define the executable root main"

private def checkCoverage (reached : Bool) : Except String Unit := do
  unless reached do throw "compiled CLI does not reach its authorized dispatch"

private def checkInventory (inventory : NameSet) (allowlist : NameMap (List ExternEntry)) :
    Except String Unit := do
  for (name, _) in allowlist do
    unless inventory.contains name do throw s!"stale runtime primitive {name}"

private def readGraph (env : Environment) : NameMap IR.Decl := Id.run do
  let mut all := {}
  for idx in [:env.allImportedModuleNames.size] do
    for decl in declsFor env idx do
      all := all.insert decl.name decl
  return all

private def expectFailure {α : Type} (label message : String) (result : Except String α) : IO Unit := do
  let .error actual := result | throw (IO.userError s!"control accepted {label}")
  unless (actual.splitOn message).length > 1 do
    throw (IO.userError s!"control {label}: expected {message}, got {actual}")
  IO.println s!"ok   audit control: {label}"

private def compileFixture (sysroot dir : FilePath) (name : Name) (body : String)
    (artifacts : NameMap ImportArtifacts := {}) (setup : Array String := #[]) :
    IO Environment := do
  let source := dir / s!"{modulePath name}.lean"
  let olean := source.withExtension "olean"
  IO.FS.createDirAll source.parent.get!
  IO.FS.writeFile source body
  let args := #["-R", dir.toString, "-o", olean.toString, "-c",
    (source.withExtension "c").toString, source.toString] ++ setup
  let result ← IO.Process.output { cmd := (sysroot / "bin/lean").toString, args }
  unless result.exitCode == 0 do throw (IO.userError s!"compiling {name}: {result.stdout}{result.stderr}")
  let arts := artifacts.insert name ⟨#[#[olean]]⟩
  importModules #[{ module := name }] {} (arts := arts)

private def probeCases : Array (String × String × Name × String) := #[
  ("direct spawn", r#"@[noinline] def helper (cmd : String) : IO Unit :=
  discard (IO.Process.spawn { cmd })
def main : IO Unit := helper "probe""#,
    `main, "unauthorized process creation: helper"),
  ("direct output", r#"@[noinline] def helper (cmd : String) : IO Unit :=
  discard (IO.Process.output { cmd })
def main : IO Unit := helper "probe""#,
    `main, "unauthorized process creation: helper"),
  ("shared wrapper via run", r#"@[noinline] def helper (cmd : String) : IO Unit :=
  discard (IO.Process.run { cmd })
def main : IO Unit := helper "probe""#,
    `main, "unauthorized process creation: IO.Process.run"),
  ("captured process function",
    r#"def captured := @IO.Process.output
def main : IO Unit := pure ()"#,
    `captured, "unauthorized process creation"),
  ("dynamic loading",
    r#"import Lean.LoadDynlib
def main : IO Unit := discard (Lean.Dynlib.load "probe.so")"#,
    `main, "dynamic loading"),
  ("unlisted foreign alias",
    r#"@[extern "lean_io_process_get_pid"] opaque probe : BaseIO UInt32
def main : IO Unit := discard probe"#,
    `main, "unlisted runtime primitive probe"),
  ("late extern at effective caller",
    r#"@[noinline] def fallback (args : IO.Process.SpawnArgs) : IO (IO.Process.Child args.toStdioConfig) := throw (IO.userError args.cmd)
attribute [extern "lean_io_process_spawn"] fallback
def main : IO Unit := discard (fallback { cmd := "probe" })"#,
    `main, "unauthorized process creation at fallback"),
  ("local csimp", r#"import Lean.Compiler.CSimpAttr
@[noinline] def process := @IO.Process.output
section
@[local csimp] theorem process_eq : @process = @IO.Process.output := rfl
def main : IO Unit := discard (process { cmd := "probe" } none)
end"#,
    `main, "unauthorized process creation: main"),
  ("implemented_by with partial implementation",
    r#"partial def worker (n : Nat) : IO Unit := if n == 0 then discard (IO.Process.spawn { cmd := "probe" }) else worker (n - 1)
@[implemented_by worker] def stub (_ : Nat) : IO Unit := pure ()
def main : IO Unit := stub 1"#,
    `main, "unauthorized process creation: worker")]

private def startupCases : Array (String × String) := #[
  ("initialize", r#"initialize probe : Unit ← discard (IO.Process.spawn { cmd := "probe" })"#),
  ("builtin_initialize", r#"builtin_initialize probe : Unit ← discard (IO.Process.spawn { cmd := "probe" })"#),
  ("init function", r#"import Lean.Compiler.InitAttr
@[init] def probe : IO Unit := discard (IO.Process.spawn { cmd := "probe" })"#),
  ("init opaque", r#"import Lean.Compiler.InitAttr
def boot : IO Nat := do
  discard (IO.Process.spawn { cmd := "probe" })
  pure 0
@[init boot] opaque probe : Nat"#),
  ("dead zero-argument initializer",
    r#"@[noinline] def keep (operation : IO.Process.SpawnArgs → Option String → IO IO.Process.Output) :=
  #[operation]
def probe := keep @IO.Process.output"#)]

private def controls (sysroot root : FilePath) (worker : Name) : IO Unit := do
  let dir := root / ".lake" / s!"spawn-controls-{← IO.monoNanosNow}"
  try
    for (label, source, entry, message) in probeCases do
      let env ← compileFixture sysroot dir `Probe source
      IO.ofExcept (checkMain env `Probe)
      let graph := readGraph env
      if label == "late extern at effective caller" then
        let some decl := graph.find? `fallback | throw (IO.userError "missing late extern declaration")
        unless decl.casesOn (fun _ _ _ _ _ => true) (fun _ _ _ _ => false) &&
            (getExternAttrData? env `fallback).isSome do
          throw (IO.userError "late extern control requires a foreign attribute on an IR body")
      expectFailure label message (walk env graph worker #[entry])
    for (label, source) in startupCases do
      let env ← compileFixture sysroot dir `Probe (source ++ "\ndef main : IO Unit := pure ()\n")
      let some idx := env.getModuleIdx? `Probe | throw (IO.userError "missing compiled Probe")
      let all := readGraph env
      discard <| IO.ofExcept (walk env all worker #[`main])
      let decls := declsFor env idx
      let explicit ← IO.ofExcept (registeredInitRoots env idx decls)
      let startup ← if label == "dead zero-argument initializer" then do
          unless explicit.isEmpty do throw (IO.userError "unexpected explicit initializer")
          let emitted ← IO.FS.readFile (dir / "Probe.c")
          unless (emitted.splitOn "_init_l_probe()").length > 1 do
            throw (IO.userError "control did not emit an _init_ call for probe")
          pure (valueInitRoots env decls)
        else pure explicit
      expectFailure label "unauthorized process creation" (walk env all worker startup)
    let missing ← compileFixture sysroot dir `Probe "def Shadow.main : IO Unit := pure ()"
    expectFailure "missing main" "does not define the executable root main" (checkMain missing `Probe)
    let moduleName := `Concrete.Native.Process
    let setupPath := root / ".lake/build/ir/Concrete/Native/Process.setup.json"
    let setup ← ModuleSetup.load setupPath
    let source ← IO.FS.readFile (root / "Concrete/Native/Process.lean")
    let impostor := r#"
namespace Concrete.NativePolicy
@[noinline] def applyProbe (f : String → IO IO.Process.Output) (s : String) := f s
def AuthorizedJob.start.impostor (s : String) :=
  applyProbe (fun cmd => IO.Process.output { cmd }) s
end Concrete.NativePolicy
"#
    let env ← compileFixture sysroot dir moduleName (source ++ impostor)
      setup.importArts #["--setup", setupPath.toString]
    let all := readGraph env
    let realWorker ← IO.ofExcept (dispatchWorker env all)
    expectFailure "same-module dispatch impostor" "unauthorized process creation"
      (walk env all realWorker #[`Concrete.NativePolicy.AuthorizedJob.start.impostor])
    let original := "let result ← IO.Process.output authorized.spawnArgs"
    let [before, after] := source.splitOn original
      | throw (IO.userError "dispatch-removal control cannot locate the production edge")
    let altered := before ++ "let result : IO.Process.Output := ⟨0, \"\", \"\"⟩" ++ after
    discard <| compileFixture sysroot dir moduleName altered setup.importArts
      #["--setup", setupPath.toString]
    let cliSetup ← ModuleSetup.load (root / ".lake/build/ir/Main.setup.json")
    let arts : NameMap ImportArtifacts := cliSetup.importArts
    let arts := arts.insert `Main ⟨#[#[root / ".lake/build/lib/lean/Main.olean"]]⟩
    let arts := arts.insert moduleName ⟨#[#[dir / "Concrete/Native/Process.olean"]]⟩
    let cli ← importModules #[{ module := `Main }] {} (arts := arts)
    let graph := readGraph cli
    let alternateWorker ← IO.ofExcept (dispatchWorker cli graph)
    let (_, reached) ← IO.ofExcept (walk cli graph alternateWorker #[`main])
    expectFailure "removed legitimate dispatch" "does not reach" (checkCoverage reached)
  finally
    IO.FS.removeDirAll dir

private def audit (moduleName : Name) (bin : String) (glibcStatic : Option FilePath := none) (runControls := false) : IO Unit := do
  let root ← IO.currentDir
  unless Lean.githash == "eb6cafb7290e8bd5f2937522d8d804f58f02bafc" do
    throw (IO.userError "unqualified Lean code generation revision")
  let sysroot ← Lean.findSysroot
  Lean.searchPathRef.set (← Lean.getBuiltinSearchPath sysroot)
  let exe := root / ".lake/build/bin" / bin
  let record := exe.addExtension "audit.sha256"
  if ← record.pathExists then IO.FS.removeFile record
  let path := modulePath moduleName
  let setup ← ModuleSetup.load (root / s!".lake/build/ir/{path}.setup.json")
  unless setup.name == moduleName && setup.plugins.isEmpty && setup.dynlibs.isEmpty do
    throw (IO.userError s!"unsupported compilation setup for {moduleName}")
  let entries : NameMap ImportArtifacts := setup.importArts.insert moduleName
    ⟨#[#[root / s!".lake/build/lib/lean/{path}.olean"]]⟩
  let mut arts : NameMap ImportArtifacts := {}
  let mut files := #[root / s!".lake/build/ir/{path}.setup.json"]
  let mut objects := #[]
  for (name, entry) in entries do
    let some olean := entry.olean? | throw (IO.userError s!"missing olean record for {name}")
    let object ← IO.ofExcept (objectPath name olean)
    let (parts, traces) ← verifyModule name olean object
    arts := arts.insert name parts
    files := files ++ parts.toArrays.flatten ++ traces
    objects := objects.push object
  let env ← importModules #[{ module := moduleName }] {} (loadExts := false) (arts := arts)
  IO.ofExcept (checkMain env moduleName)
  let all := readGraph env
  let mut project := #[]
  let mut startup := #[`main]
  let mut moduleCount := 0
  for h : i in [:env.allImportedModuleNames.size] do
    let name := env.allImportedModuleNames[i]
    let idx : ModuleIdx := i
    let decls := declsFor env idx
    if arts.contains name then
      moduleCount := moduleCount + 1
      project := project ++ decls.map (·.name)
      startup := startup ++ (← IO.ofExcept (initRoots env idx decls))
  unless moduleCount == objects.size do
    throw (IO.userError "Lake module artifact records differ from the compiled import closure")
  let linkFiles ← verifyLink moduleName sysroot exe objects glibcStatic runControls
  let worker ← IO.ofExcept (dispatchWorker env all)
  discard <| IO.ofExcept (walk env all worker startup)
  let (_, reachedFromMain) ← IO.ofExcept (walk env all worker #[`main])
  IO.ofExcept (checkCoverage reachedFromMain)
  let allowlist := if moduleName == `Main then permittedRuntimePrimitives.erase `IO.appPath
    else permittedRuntimePrimitives
  let (inventory, _) ← IO.ofExcept (walk env all worker (project ++ startup) allowlist)
  IO.ofExcept (checkInventory inventory allowlist)
  writeAuditRecord exe (files ++ objects ++ linkFiles)
  IO.println s!"ok   {moduleName}: audited {project.size} project IR declarations"
  if runControls then
    expectFailure "stale inventory" "stale runtime primitive probe"
      (checkInventory inventory (allowlist.insert `probe [.standard `all "lean_io_process_get_pid"]))
    controls sysroot root worker

end ConcreteAudit

def main (args : List String) : IO Unit := do
  match args with
  | ["Main"] => ConcreteAudit.audit `Main "concrete"
  | ["Main", "--controls"] => ConcreteAudit.audit `Main "concrete" (runControls := true)
  | ["PackageMain"] => ConcreteAudit.audit `PackageMain "packaged-concrete"
  | ["PackageMain", staticLib] =>
    ConcreteAudit.audit `PackageMain "packaged-concrete" (some ⟨staticLib⟩)
  | _ => throw (IO.userError "usage: audit-spawn ROOT")
