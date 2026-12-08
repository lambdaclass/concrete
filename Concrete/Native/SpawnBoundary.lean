import Lean.Environment
import Lean.Util.FoldConsts
import Concrete.Native.Process

open Lean

namespace Concrete.Native

/-- Follow reachable compiler and entry-point definitions, including private helpers.
Inspect opaque type and predicate bodies too. Refuse opaque executable declarations,
whose compiled bodies can differ from what the kernel sees. -/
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
    if (info matches .opaqueInfo _) && !info.type.getForallBody.isSort then
      throw s!"{name} is opaque in the authorized spawn call graph"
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
        let localToEntry := entryModules.contains (env.getModuleIdxFor? called)
        if localToEntry || (`Concrete).isPrefixOf (privateToUserName called) then
          pending := pending.push called
  unless reached do throw "the production runner does not reach its authorized spawn boundary"

end Concrete.Native
