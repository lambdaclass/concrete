import Lean.Compiler.ExternAttr
import Lean.Compiler.ImplementedByAttr
import Lean.Compiler.CSimpAttr
import Lean.Compiler.IR
import Lean.Compiler.Old
import Lean.OriginalConstKind
import Lean.Setup
import Lean.Util.FoldConsts
import Concrete.Native.RuntimePrimitives
import Concrete.Native.Process

open Lean

namespace Concrete.Native

private def compilerReplacements (env : Environment) : NameMap (Array Name) := Id.run do
  let mut replacements := {}
  -- Read serialized entries directly. Importing the audited module need not run initializers
  -- or load plugins. Include scoped and overwritten entries, which earlier code may have used.
  for idx in [:env.allImportedModuleNames.size] do
    for entry in Compiler.CSimp.ext.ext.getModuleEntries env idx (level := .private) do
      let replacement := match entry with
        | .global entry | .scoped _ entry => entry
      let targets := (replacements.find? replacement.fromDeclName).getD #[]
      replacements := replacements.insert replacement.fromDeclName (targets.push replacement.toDeclName)
  return replacements

private def checkPrimitive (name : Name) (data : ExternAttrData) (authorized : Bool) :
    Except String Unit := do
  unless permittedRuntimePrimitives.find? name == some data.entries do
    throw s!"unlisted runtime primitive {name}"
  if name == ``IO.Process.spawn && !authorized then
    throw s!"unauthorized process creation {name}"

private def irForeignData (decl : IR.Decl) : Option ExternAttrData :=
  decl.casesOn (fun _ _ _ _ _ => none) (fun _ _ _ data => some data)

-- The emitted IR also preserves edges that cannot be recovered from serialized attributes
-- (for example a local csimp in a section) and the compiler's synthetic closures and wrappers.
private def checkEmittedIR (env : Environment) (roots : Array Name) (requireSpawn : Bool) :
    Except String Unit := do
  let start := ``Concrete.NativePolicy.AuthorizedJob.start
  let startModule := env.getModuleIdxFor? start
  let mut pending := roots.map fun name => (name, false)
  let mut seen : Std.HashSet (Name × Bool) := {}
  let mut reachedSpawn := false
  while let some item@(name, authorized) := pending.back? do
    pending := pending.pop
    if seen.contains item then continue
    seen := seen.insert item
    let some decl := IR.findEnvDecl env name | throw s!"missing compiled spawn-boundary declaration {name}"
    if let some data := irForeignData decl then
      checkPrimitive name data authorized
      reachedSpawn := reachedSpawn || name == ``IO.Process.spawn
    let ownedByStart := name == start ||
      (start.isPrefixOf name && !env.contains name && env.getModuleIdxFor? name == startModule)
    for called in IR.collectUsedDecls env [decl] do
      pending := pending.push (called, authorized || (ownedByStart && called == ``IO.Process.output))
  if requireSpawn && !reachedSpawn then
    throw "compiled code does not reach the authorized spawn boundary"

/-- Audit compiled roots in a private-level import environment. Follow compiler replacements
as well as Lean bodies, and check each foreign leaf against the exact runtime symbol table.
Track authorization per path so a shared wrapper cannot hide a second route to spawn. -/
def checkSpawnBoundary (env : Environment) (roots : Array Name) (requireSpawn : Bool := true) :
    Except String Unit := do
  for root in roots do
    unless (env.getModuleIdxFor? root).isSome do
      throw s!"spawn-boundary root {root} must come from a compiled module"
  let replacements := compilerReplacements env
  let mut pending := roots.map fun name => (name, false)
  let mut seen : Std.HashSet (Name × Bool) := {}
  let mut reachedSpawn := false
  while let some item@(name, authorized) := pending.back? do
    pending := pending.pop
    if seen.contains item then continue
    seen := seen.insert item
    let some info := env.find? name | throw s!"missing spawn-boundary declaration {name}"
    let foreign := getExternAttrData? env name
    if let some data := foreign then
      checkPrimitive name data authorized
      reachedSpawn := reachedSpawn || name == ``IO.Process.spawn
    let implementation := Compiler.getImplementedBy? env name
    let recursive := Compiler.mkUnsafeRecName name
    let mut replacementsForName := (replacements.find? name).getD #[]
    if let some target := implementation then replacementsForName := replacementsForName.push target
    if env.contains recursive then replacementsForName := replacementsForName.push recursive
    for called in replacementsForName do
      pending := pending.push (called, authorized)
    -- All allowed foreign entries supply the compiled implementation for every backend.
    if foreign.isSome then continue
    let body := match info with
      | .defnInfo definition => some definition.value
      | .opaqueInfo definition =>
        if definition.value.getAppFn.isConstOf name then none else some definition.value
      | _ => none
    if let some body := body then
      for called in body.getUsedConstants do
        pending := pending.push (called, authorized ||
          (name == ``Concrete.NativePolicy.AuthorizedJob.start && called == ``IO.Process.output))
    else if replacementsForName.isEmpty &&
        (getOriginalConstKind? env name matches some .opaque | some .defn) then
      throw s!"unlisted opaque runtime primitive {name}"
  if requireSpawn && !reachedSpawn then
    throw "the production runner does not reach its authorized spawn boundary"
  checkEmittedIR env roots requireSpawn

/-- Import the artifact Lake built, including private bodies, without executing initializers. -/
def importSpawnModule (moduleName : Name) : IO Environment := do
  let path := "/".intercalate (moduleName.components.map toString)
  let setup ← ModuleSetup.load s!".lake/build/ir/{path}.setup.json"
  let artifacts := setup.importArts.insert moduleName
    ⟨#[#[s!".lake/build/lib/lean/{path}.olean"]]⟩
  importModules #[{ module := moduleName }] {} (arts := artifacts)

/-- Audit the unqualified executable root owned by the compiled module. -/
def auditSpawnModule (moduleName : Name) : IO (Except String Unit) := do
  let env ← importSpawnModule moduleName
  let owner := (env.getModuleIdxFor? `main).bind (fun idx => env.allImportedModuleNames[idx.toNat]?)
  unless owner == some moduleName do
    return .error s!"{moduleName} does not define the executable root main"
  return checkSpawnBoundary env #[`main]

end Concrete.Native
