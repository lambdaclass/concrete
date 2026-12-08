import Lean.Compiler.ExternAttr
import Lean.Compiler.ImplementedByAttr
import Lean.Util.FoldConsts
import Concrete.Native.Process

open Lean

namespace Concrete.Native

private def isProjectModule (name : Name) : Bool :=
  #[`Concrete, `ConcreteSpec, `ConcreteSpecEvidence, `ConcreteChecks].any (·.isPrefixOf name) ||
    #[`Main, `PackageMain, `NativePolicy, `PolicyPlatform, `PolicyAnchor, `PackageVersion].contains name

/-- Follow reachable declaration bodies across module boundaries, including external Lean
wrappers. The only permitted spawn edge is the authorized runner's call to Process.output.
In the pinned runtime, getPID is the only process FFI leaf needed outside that edge.
Project definitions must expose the same executable body to this audit and to codegen. -/
def checkSpawnBoundary (env : Environment) (roots : Array Name) : Except String Unit := do
  let entryModules := roots.map env.getModuleIdxFor?
  let mut pending := roots
  let mut seen : Std.HashSet Name := {}
  let mut reached := false
  while let some name := pending.back? do
    pending := pending.pop
    if seen.contains name then continue
    seen := seen.insert name
    let some info := env.find? name | throw s!"missing spawn-boundary declaration {name}"
    let moduleIdx := env.getModuleIdxFor? name
    let project := entryModules.contains moduleIdx ||
      (moduleIdx.bind fun idx => env.allImportedModuleNames[idx.toNat]?).any isProjectModule
    let implementation := Lean.Compiler.getImplementedBy? env name
    let foreign := Lean.isExtern env name
    if project then
      if info.isUnsafe || implementation.isSome || foreign then
        throw s!"{name} has an unchecked implementation in the authorized spawn call graph"
      if (info matches .opaqueInfo _) && !info.type.getForallBody.isSort then
        throw s!"{name} is opaque in the authorized spawn call graph"
    if name == ``IO.Process.output || name == ``IO.Process.run ||
        ((`IO.Process).isPrefixOf name && foreign && name != ``IO.Process.getPID) then
      throw s!"reached unauthorized process operation {name}"
    if let some implementation := implementation then
      pending := pending.push implementation
    let body := match info with
      | .defnInfo definition => some definition.value
      | .opaqueInfo definition => some definition.value
      | _ => none
    if let some body := body then
      for called in body.getUsedConstants do
        if called == ``IO.Process.output || called == ``IO.Process.spawn || called == ``IO.Process.run then
          unless name == ``Concrete.NativePolicy.AuthorizedJob.start && called == ``IO.Process.output do
            throw s!"{name} bypasses the authorized spawn boundary through {called}"
          reached := true
        else
          pending := pending.push called
  unless reached do throw "the production runner does not reach its authorized spawn boundary"

end Concrete.Native
