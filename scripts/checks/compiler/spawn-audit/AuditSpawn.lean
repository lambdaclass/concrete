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
  match decl with
  | .fdecl (body := body) .. =>
    ((IR.CollectUsedDecls.collectFnBody body).run env).run {} |>.2.order
  | .extern .. => #[]

private def fullAttribute {α : Type} [Inhabited α] (attr : ParametricAttribute α) (env : Environment)
    (name : Name) : Option α := do
  let idx ← env.getModuleIdxFor? name
  let entries := attr.ext.getModuleEntries env idx (level := .private)
  let (_, value) ← if attr.preserveOrder then entries.find? (·.1 == name)
    else entries.binSearch (name, default) (fun a b => Name.quickLt a.1 b.1)
  return value

private def foreign (env : Environment) (decl : IR.Decl) : Option (List ExternEntry) :=
  (fullAttribute externAttr env decl.name).map (·.entries) <|>
    decl.casesOn (fun _ _ _ _ _ => none) (fun _ _ _ data => some data.entries)

private def initTargets (env : Environment) (name : Name) : Array Name :=
  #[fullAttribute builtinInitAttr env name, fullAttribute regularInitAttr env name]
    |>.filterMap fun target => target.filter (! ·.isAnonymous)

private def dispatch : Name := `Concrete.NativePolicy.AuthorizedJob.start
private def dispatchModule : Name := `Concrete.Native.Process
private def output : Name := `IO.Process.output
private def spawn : Name := `IO.Process.spawn

/-- ReduceArity's worker is pinned to the compiler's exact name and must be reached directly
by the source declaration. A user declaration cannot supply the generated worker. -/
private def dispatchWorker (env : Environment) (decls : NameMap IR.Decl) : Except String Name := do
  let worker := dispatch ++ `_redArg
  let some parent := decls.find? dispatch | throw "missing AuthorizedJob.start"
  let some child := decls.find? worker | throw "missing AuthorizedJob.start compiler worker"
  let some owner := env.getModuleIdx? dispatchModule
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
    "dlsym", "LoadLibraryA", "LoadLibraryW", "GetProcAddress", "lean_dynlib_get",
    "lean_dynlib_symbol_run_as_init", "lean_run_mod_init_core", "lean_run_init"].contains symbol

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

/-- `Lean.finalizeImport`, and the declaration it calls only when its `loadExts` argument is true
(`if loadExts then env ← finalizePersistentExtensions env moduleData opts`, Lean v4.35.0,
`src/lean/Lean/Environment.lean:2404`). That declaration runs the imported modules' `[init]`
declarations (`runInitAttrs`) and reloads attributes (`updateEnvAttributes`). -/
private def finalizeImport : Name := `Lean.finalizeImport
private def finalizeExtensions : Name :=
  Name.num `_private.Lean.Environment 0 ++ `Lean.finalizePersistentExtensions

/-- The position of `loadExts` among `finalizeImport`'s compiled parameters (`s imports opts
trustLevel leakEnv loadExts level isModule loadIRSig` and the `IO` world), checked against its IR
(`checkFinalizeImport`). -/
private def loadExtsIndex : Nat := 5

/-- `finalizeImport`'s compiled declaration has ten parameters, `loadExts` an unboxed `Bool`. -/
private def checkFinalizeImport (decls : NameMap IR.Decl) : Except String Unit := do
  let some decl := decls.find? finalizeImport | return
  let params := decl.params
  unless params.size == 10 && (params[loadExtsIndex]?.map (·.ty) == some .uint8) do
    throw "unexpected compiled shape of Lean.finalizeImport"

/-- The variables a body binds to the literal `0` of type `u8`: `false`. -/
private partial def falseVars : IR.FnBody → Array IR.VarId → Array IR.VarId
  | .vdecl x .uint8 (.lit (.num 0)) b, acc => falseVars b (acc.push x)
  | .jdecl _ _ v b, acc => falseVars b (falseVars v acc)
  | .case _ _ _ alts, acc => alts.foldl (fun acc alt => falseVars alt.body acc) acc
  | b, acc => if b.isTerminal then acc else falseVars b.body acc

/-- Whether a body uses `finalizeImport` other than by a full application whose `loadExts` is a
variable bound to the literal `false` (`falses`). -/
private partial def mayLoadExtensions (falses : Array IR.VarId) : IR.FnBody → Bool
  | .vdecl _ _ (.fap c ys) b =>
    (c == finalizeImport && !(match ys[loadExtsIndex]? with
      | some (.var x) => falses.contains x
      | _ => false)) || mayLoadExtensions falses b
  | .vdecl _ _ (.pap c _) b => c == finalizeImport || mayLoadExtensions falses b
  | .jdecl _ _ v b => mayLoadExtensions falses v || mayLoadExtensions falses b
  | .case _ _ _ alts => alts.any (mayLoadExtensions falses ·.body)
  | b => !b.isTerminal && mayLoadExtensions falses b.body

/-- The references the walk follows from a declaration: its IR references (`edges`), where
`finalizeImport`'s reference to `finalizeExtensions` is followed only from a caller that may pass
`loadExts` other than `false` (`mayLoadExtensions`), as an edge of that caller. -/
private def walkEdges (env : Environment) (decl : IR.Decl) : Array Name :=
  let targets := edges env decl
  if decl.name == finalizeImport then targets.filter (· != finalizeExtensions)
  else match decl with
    | .fdecl (body := body) .. =>
      if mayLoadExtensions (falseVars body #[]) body then targets.push finalizeExtensions else targets
    | .extern .. => targets

/-- Walk project bodies and only the referenced portion of the trusted sysroot archives.
The latter contain Lean tools and runtime services outside the executable's own code. -/
private def walk (env : Environment) (decls : NameMap IR.Decl) (worker : Name)
    (roots : Array Name) (allowlist := permittedRuntimePrimitives) (scanBodies := false) :
    Except String (NameSet × Bool) := do
  checkFinalizeImport decls
  let mut pending := roots
  let mut seen : NameSet := {}
  let mut inventory : NameSet := {}
  let mut reachedDispatch := false
  while let some name := pending.back? do
    pending := pending.pop
    if seen.contains name then continue
    seen := seen.insert name
    let some decl := decls.find? name | throw s!"unresolved compiled declaration {name}"
    let binding := foreign env decl
    if let some data := binding then
      checkForeign allowlist name data
      inventory := inventory.insert name
    let targets := if scanBodies || binding.isNone then walkEdges env decl else #[]
    for target in targets ++ initTargets env name do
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
  let regular := regularInitAttr.ext.getModuleEntries env idx (level := .private)
  let regularIR := regularInitAttr.ext.getModuleIREntries env idx
  let builtin := builtinInitAttr.ext.getModuleEntries env idx (level := .private)
  for entries in [regular, regularIR, builtin] do
    for (name, initializer) in entries do
      let target := if initializer.isAnonymous then name else initializer
      unless names.contains name && names.contains target do
        throw s!"missing initializer declaration {name} → {target}"
      roots := roots.push target
  return roots

-- Zero-argument bodies include the values evaluated by the module initializer.
-- This deliberately includes static and lazy closed values, whose emitter-only
-- classification is not serialized in the compiled environment.
private def valueInitRoots (decls : Array IR.Decl) : Array Name :=
  decls.foldl (fun roots d =>
    if d.params.isEmpty && d.casesOn (fun _ _ _ _ _ => true) (fun _ _ _ _ => false)
      then roots.push d.name else roots) #[]

private def initRoots (env : Environment) (idx : ModuleIdx) (decls : Array IR.Decl) :
    Except String (Array Name) := do
  return (← registeredInitRoots env idx decls) ++ valueInitRoots decls

private def checkMain (env : Environment) (moduleName : Name) : Except String Unit := do
  let owner := (env.getModuleIdxFor? `main).bind (fun idx => env.allImportedModuleNames[idx.toNat]?)
  unless owner == some moduleName do throw s!"{moduleName} does not define the executable root main"

private def checkCoverage (reached : Bool) : Except String Unit := do
  unless reached do throw "compiled CLI does not reach its authorized dispatch"

private def checkInventory (inventory : NameSet) (allowlist : NameMap (List ExternEntry)) :
    Except String Unit := do
  let stale := allowlist.toList.filterMap fun (name, _) => if inventory.contains name then none else some name
  unless stale.isEmpty do throw s!"stale runtime primitive {", ".intercalate (stale.map toString)}"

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

/-- Compile `body` as module `name` under `dir` and return its artifacts. -/
private def compileModule (sysroot dir : FilePath) (name : Name) (body : String)
    (setup : Array String := #[]) : IO ImportArtifacts := do
  let source := dir / s!"{modulePath name}.lean"
  let olean := source.withExtension "olean"
  let parts := #[olean, olean.addExtension "server", olean.addExtension "private"]
  let ir := source.withExtension "ir"
  let irParts := #[ir.addExtension "sig", ir]
  for path in parts ++ irParts do
    if ← path.pathExists then IO.FS.removeFile path
  IO.FS.createDirAll source.parent.get!
  IO.FS.writeFile source body
  let args := #["-R", dir.toString, "-o", olean.toString, "-c",
    (source.withExtension "c").toString, source.toString] ++ setup
  let result ← IO.Process.output { cmd := (sysroot / "bin/lean").toString, args }
  unless result.exitCode == 0 do throw (IO.userError s!"compiling {name}: {result.stdout}{result.stderr}")
  let parts ← parts.filterM fun path => path.pathExists
  let irParts ← irParts.filterM fun path => path.pathExists
  return ⟨#[parts, irParts]⟩

private def compileFixture (sysroot dir : FilePath) (name : Name) (body : String)
    (artifacts : NameMap ImportArtifacts := {}) (setup : Array String := #[]) :
    IO Environment := do
  let arts := artifacts.insert name (← compileModule sysroot dir name body setup)
  importModules #[{ module := name }] {} (level := .private) (arts := arts)

/-- A program importing `Init` as `concrete verify` imports its library, with `loadExts` given. -/
private def extensionLoading (loadExts : String) : String :=
  s!"import Lean.Environment
open Lean in
def main : IO Unit := do
  let imports := #[\{ module := `Init : Import }]
  let (_, s) ← (importModulesCore imports).run
  discard (finalizeImport s imports \{} (leakEnv := false) (loadExts := {loadExts}))"

private def probeCases : Array (String × String × Name × String) := #[
  ("direct spawn", r#"@[noinline] def helper (cmd : String) : IO Unit :=
  discard (IO.Process.spawn { cmd })
def main : IO Unit := helper "probe""#,
    `main, "unauthorized process creation: helper"),
  ("direct output", r#"@[noinline] def helper (cmd : String) : IO Unit :=
  discard (IO.Process.output { cmd })
def main : IO Unit := helper "probe""#,
    `main, "unauthorized process creation: helper"),
  ("captured process function",
    r#"@[noinline] def keep (operation : IO.Process.SpawnArgs → Option String → IO IO.Process.Output) :=
  some operation
@[noinline] def captured (_ : Nat) := keep @IO.Process.output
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
  ("late extern fallback body",
    r#"@[noinline] def fallback (args : IO.Process.SpawnArgs) : IO UInt32 := do
  discard (IO.Process.spawn args)
  pure 0
attribute [extern "lean_io_process_get_pid"] fallback
def main : IO Unit := pure ()"#,
    `fallback, "unauthorized process creation: fallback references IO.Process.spawn"),
  ("foreign initializer edge", r#"import Lean.Compiler.InitAttr
def boot : IO UInt32 := do
  discard (IO.Process.spawn { cmd := "probe" })
  pure 0
@[extern "lean_io_process_get_pid", init boot] opaque foreignValue : UInt32
def main : IO Unit := pure ()"#,
    `foreignValue, "unauthorized process creation: boot references IO.Process.spawn"),
  ("private late extern",
    r#"module
@[noinline] private def fallback (args : IO.Process.SpawnArgs) : IO (IO.Process.Child args.toStdioConfig) :=
  throw (IO.userError args.cmd)
attribute [extern "lean_io_process_spawn"] fallback
public def main : IO Unit := discard (fallback { cmd := "probe" })"#,
    `main, "unauthorized process creation at _private.Probe"),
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
    `main, "unauthorized process creation: worker"),
  ("import loading environment extensions", extensionLoading "true", `main,
    "unlisted runtime primitive _private.Lean.Environment.0.Lean.runInitAttrs")]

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

private partial def hasProcessPap : IR.FnBody → Bool
  | .vdecl _ _ (.pap target _) body =>
    target == output || target == output ++ `_boxed || hasProcessPap body
  | .jdecl _ _ value body => hasProcessPap value || hasProcessPap body
  | .case _ _ _ alternatives => alternatives.any (hasProcessPap ·.body)
  | body => !body.isTerminal && hasProcessPap body.body

/-- Import the executable root `moduleName` with every project module at its path in `arts`. -/
private def importClosure (moduleName : Name) (arts : NameMap ImportArtifacts) : IO Environment :=
  importModules #[{ module := moduleName }] {} (loadExts := false) (level := .private) (arts := arts)

/-- The production check of an imported closure (`importClosure`): the executable root, the project
modules `arts` names, the dispatch worker, the walks from the startup roots and from `main`, the
coverage of the dispatch and the runtime-primitive inventory. The audit and the dispatch-removal
control (`checkDispatchRemoval`) both call it. Returns the number of project declarations, the
inventory and its allowlist. -/
private def auditGraph (env : Environment) (moduleName : Name) (arts : NameMap ImportArtifacts) :
    Except String (Nat × NameSet × NameMap (List ExternEntry)) := do
  checkMain env moduleName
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
      startup := startup ++ (← initRoots env idx decls)
  unless moduleCount == arts.size do
    throw "Lake module artifact records differ from the compiled import closure"
  let worker ← dispatchWorker env all
  discard <| walk env all worker startup
  let (_, reachedFromMain) ← walk env all worker #[`main]
  checkCoverage reachedFromMain
  -- `concrete verify` exists in the development CLI (`Main`, through `Native.DevCli`) only.
  let allowlist := if moduleName == `Main then permittedRuntimePrimitives
    else verifyPrimitives.foldl (·.erase ·) permittedRuntimePrimitives
  let (inventory, _) ← walk env all worker (project ++ startup) allowlist (scanBodies := true)
  checkInventory inventory allowlist
  return (project.size, inventory, allowlist)

/-- A declaration only the dispatch-removal control's altered module has. -/
private def removalMarker : Name := `dispatchRemovalMarker

/-- The dispatch-removal control: `setupPath` records the audited closure with the dispatch
module's artifacts replaced by those of its source without the process start
(`prepareDispatchRemoval`). Every other module is the production one, compiled against the original
dispatch module. That is sound for this control. Lean does not check an import's hash, and the walk
resolves each reference by name, so a reference to the dispatch reads the altered body, and a
reference to a declaration the altered module no longer has fails as unresolved. A copy of the
original body that the compiler inlined or specialised into an importer still references
`IO.Process.output` from a declaration other than the worker; if the startup roots or `main` reach
it, the walk refuses it with its own message. Either outcome fails the control; neither passes it.
A copy that neither reaches does not affect the control: the coverage check fails before the walk
over every project declaration, which the audit itself always runs. The marker shows that the
altered module was loaded. -/
private def checkDispatchRemoval (setupPath : FilePath) : IO Unit := do
  let setup ← ModuleSetup.load setupPath
  let env ← importClosure setup.name setup.importArts
  let some owner := env.getModuleIdx? dispatchModule
    | throw (IO.userError "dispatch-removal control: the closure lacks the dispatch module")
  unless (declsFor env owner).any (·.name == removalMarker) do
    throw (IO.userError "dispatch-removal control did not load the altered dispatch module")
  expectFailure "removed legitimate dispatch" "compiled CLI does not reach its authorized dispatch"
    (auditGraph env setup.name setup.importArts)

/-- Compile the dispatch module's source with its process start removed, under its recorded setup,
and write the setup `checkDispatchRemoval` reads: the audited artifacts with this one module
replaced. -/
private def prepareDispatchRemoval (sysroot dir : FilePath) (moduleName : Name)
    (arts : NameMap ImportArtifacts) (setupPath : FilePath) (source : String) : IO FilePath := do
  let original := "let result ← IO.Process.output authorized.spawnArgs"
  let [before, after] := source.splitOn original
    | throw (IO.userError "dispatch-removal control cannot locate the production edge")
  let altered := before ++ "let result : IO.Process.Output := ⟨0, \"\", \"\"⟩" ++ after ++
    s!"\ndef {removalMarker} (n : Nat) : Nat := n\n"
  let replacement ← compileModule sysroot dir dispatchModule altered #["--setup", setupPath.toString]
  let path := dir / "dispatch-removal.setup.json"
  let setup : ModuleSetup := { name := moduleName, importArts := arts.insert dispatchModule replacement }
  IO.FS.writeFile path (toJson setup).compress
  return path

private def checkProbe (sysroot dir : FilePath) (fixture : String × String × Name × String) :
    IO Unit := do
  let (label, source, entry, message) := fixture
  let env ← compileFixture sysroot dir `Probe source
  IO.ofExcept (checkMain env `Probe)
  let graph := readGraph env
  if label == "captured process function" then
    let some idx := env.getModuleIdx? `Probe | throw (IO.userError "missing compiled Probe")
    unless (declsFor env idx).any (·.casesOn (fun _ _ _ body _ => hasProcessPap body)
        (fun _ _ _ _ => false)) do
      throw (IO.userError "captured process control did not emit a process .pap")
  if label == "late extern at effective caller" then
    let some decl := graph.find? `fallback | throw (IO.userError "missing late extern declaration")
    unless decl.casesOn (fun _ _ _ _ _ => true) (fun _ _ _ _ => false) &&
        (getExternAttrData? env `fallback).isSome do
      throw (IO.userError "late extern control requires a foreign attribute on an IR body")
  let allowlist := if label == "late extern fallback body" then
    permittedRuntimePrimitives.insert `fallback [.standard `all "lean_io_process_get_pid"]
  else if label == "foreign initializer edge" then
    permittedRuntimePrimitives.insert `foreignValue [.standard `all "lean_io_process_get_pid"]
  else permittedRuntimePrimitives
  if label == "late extern fallback body" then
    discard <| IO.ofExcept (walk env graph Name.anonymous #[entry] allowlist)
  if label == "import loading environment extensions" then
    -- The same program with `loadExts := false` passes: only the flag differs.
    let unloaded ← compileFixture sysroot dir `Probe (extensionLoading "false")
    discard <| IO.ofExcept (walk unloaded (readGraph unloaded) Name.anonymous #[entry] allowlist (scanBodies := true))
    IO.println "ok   audit control: the same import without extension loading passes"
  expectFailure label message (walk env graph Name.anonymous #[entry] allowlist (scanBodies := true))

private def checkStartup (sysroot dir : FilePath) (fixture : String × String) : IO Unit := do
  let (label, source) := fixture
  let env ← compileFixture sysroot dir `Probe (source ++ "\ndef main : IO Unit := pure ()\n")
  let some idx := env.getModuleIdx? `Probe | throw (IO.userError "missing compiled Probe")
  let all := readGraph env
  discard <| IO.ofExcept (walk env all Name.anonymous #[`main])
  let decls := declsFor env idx
  let explicit ← IO.ofExcept (registeredInitRoots env idx decls)
  let startup ← if label == "dead zero-argument initializer" then do
      unless explicit.isEmpty do throw (IO.userError "unexpected explicit initializer")
      let emitted ← IO.FS.readFile (dir / "Probe.c")
      unless (emitted.splitOn "_init_l_probe()").length > 1 do
        throw (IO.userError "control did not emit an _init_ call for probe")
      pure (valueInitRoots decls)
    else pure explicit
  expectFailure label "unauthorized process creation" (walk env all Name.anonymous startup)

/-- Run each fixture in its own process so its imported compiler environment is
released before loading the next one. `arts` are the artifacts the audit of `moduleName` verified. -/
private def controls (sysroot root : FilePath) (moduleName : Name)
    (arts : NameMap ImportArtifacts) : IO Unit := do
  let dir := root / ".lake" / s!"spawn-controls-{← IO.monoNanosNow}"
  IO.FS.createDirAll dir
  try
    let cmd := (← IO.appPath).toString
    let run (args : Array String) : IO Unit := do
      let result ← IO.Process.output { cmd, args }
      unless result.exitCode == 0 do throw (IO.userError (result.stderr ++ result.stdout))
      IO.print result.stdout
    for (mode, count) in [("probe-control", probeCases.size), ("startup-control", startupCases.size)] do
      for i in [:count] do
        run #[mode, toString i, dir.toString]
    let missing ← compileFixture sysroot dir `Probe "def Shadow.main : IO Unit := pure ()"
    expectFailure "missing main" "does not define the executable root main" (checkMain missing `Probe)
    let setupPath := root / s!".lake/build/ir/{modulePath dispatchModule}.setup.json"
    let setup ← ModuleSetup.load setupPath
    let source ← IO.FS.readFile (root / s!"{modulePath dispatchModule}.lean")
    let impostor := r#"
namespace Concrete.NativePolicy
@[noinline] def applyProbe (f : String → IO IO.Process.Output) (s : String) := f s
def AuthorizedJob.start.impostor (s : String) :=
  applyProbe (fun cmd => IO.Process.output { cmd }) s
end Concrete.NativePolicy
"#
    let shared := r#"
def unauthorizedSharedWrapper (cmd : String) : IO String := IO.Process.run { cmd }
"#
    let env ← compileFixture sysroot dir dispatchModule (source ++ impostor ++ shared)
      setup.importArts #["--setup", setupPath.toString]
    let all := readGraph env
    let realWorker ← IO.ofExcept (dispatchWorker env all)
    expectFailure "same-module dispatch impostor" "unauthorized process creation"
      (walk env all realWorker #[`Concrete.NativePolicy.AuthorizedJob.start.impostor])
    let (_, legitimate) ← IO.ofExcept (walk env all realWorker #[dispatch])
    IO.ofExcept (checkCoverage legitimate)
    expectFailure "authorized and unauthorized routes through IO.Process.output"
      "unauthorized process creation: IO.Process.run"
      (walk env all realWorker #[`unauthorizedSharedWrapper, dispatch])
    let altered ← prepareDispatchRemoval sysroot dir moduleName arts setupPath source
    run #["dispatch-removal-control", altered.toString]
  finally
    IO.FS.removeDirAll dir

private def audit (moduleName : Name) (bin : String) (glibcStatic : Option FilePath := none) (runControls := false) : IO Unit := do
  let root ← IO.currentDir
  unless Lean.githash == "eb6cafb7290e8bd5f2937522d8d804f58f02bafc" do
    throw (IO.userError "unqualified Lean code generation revision")
  let sysroot ← Lean.findSysroot
  Lean.searchPathRef.set (← Lean.getBuiltinSearchPath sysroot)
  let install ← Lake.LeanInstall.get sysroot (collocated := true)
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
    let (parts, traces) ← verifyModule install name olean object
    arts := arts.insert name parts
    files := files ++ parts.toArrays.flatten ++ traces
    objects := objects.push object
  let env ← importClosure moduleName arts
  let linkFiles ← verifyLink moduleName install exe objects glibcStatic runControls
  let (projectSize, inventory, allowlist) ← IO.ofExcept (auditGraph env moduleName arts)
  writeAuditRecord exe (files ++ objects ++ linkFiles)
  IO.println s!"ok   {moduleName}: audited {projectSize} project IR declarations"
  if runControls then
    expectFailure "stale inventory" "stale runtime primitive probe"
      (checkInventory inventory (allowlist.insert `probe [.standard `all "lean_io_process_get_pid"]))
    controls sysroot root moduleName arts

def runFixture (mode index dir : String) : IO Unit := do
  let some i := index.toNat? | throw (IO.userError "invalid audit fixture index")
  let sysroot ← Lean.findSysroot
  Lean.searchPathRef.set (← Lean.getBuiltinSearchPath sysroot)
  if mode == "probe-control" then
    let some fixture := probeCases[i]? | throw (IO.userError "unknown probe fixture")
    checkProbe sysroot ⟨dir⟩ fixture
  else
    let some fixture := startupCases[i]? | throw (IO.userError "unknown startup fixture")
    checkStartup sysroot ⟨dir⟩ fixture

def runDispatchRemoval (setupPath : FilePath) : IO Unit := do
  let sysroot ← Lean.findSysroot
  Lean.searchPathRef.set (← Lean.getBuiltinSearchPath sysroot)
  checkDispatchRemoval setupPath

end ConcreteAudit

def main (args : List String) : IO UInt32 := do
  match args with
  | ["Main"] => do
    ConcreteAudit.audit `Main "concrete"
    return 0
  | ["Main", "--controls"] => do
    ConcreteAudit.checkDriverEnvironment
    ConcreteAudit.audit `Main "concrete" (runControls := true)
    return 0
  | ["PackageMain"] => do
    ConcreteAudit.audit `PackageMain "packaged-concrete"
    return 0
  | ["PackageMain", staticLib] => do
    ConcreteAudit.audit `PackageMain "packaged-concrete" (some ⟨staticLib⟩)
    return 0
  | ["probe-control", index, dir] | ["startup-control", index, dir] =>
    ConcreteAudit.runFixture (args.headD "") index dir
    return 0
  | ["dispatch-removal-control", setup] => do
    ConcreteAudit.runDispatchRemoval ⟨setup⟩
    return 0
  | "build" :: target :: rest =>
    let (options, targets) := rest.partition (·.startsWith "--packages=")
    ConcreteAudit.buildAudited target options.toArray targets.toArray
    return 0
  | _ => ConcreteAudit.runCompiler args
