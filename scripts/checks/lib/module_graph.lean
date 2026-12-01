import Lean

/-!
The import graph of one package, as Lean resolves it: for every module of PACKAGE reachable from
the roots, the `.olean` that `LEAN_PATH` selects for it and the imports recorded in that `.olean`.

Usage: `lean --run scripts/checks/lib/module_graph.lean PACKAGE ROOT...`, where a ROOT is a module
name or a `.lean` file whose header supplies the roots. Prints one line per module,
`MODULE<TAB>OLEAN<TAB>IMPORT IMPORT ...`, in the order the modules are first reached.

The graph is read from the `.olean` files, not from the sources, so it describes what Lean will
load; scripts/checks/lib/mutant_build.py uses it to rebuild a changed module's dependents and to
check that no loaded `.olean` was built against a module that has since been rebuilt. A module in
Lean's module system has further `.olean` parts that this graph does not cover, so it is refused.
-/

open Lean

partial def visit (package : Name) (seen : IO.Ref NameSet) (module : Name) : IO Unit := do
  if module.getRoot != package || (← seen.get).contains module then return
  seen.modify (·.insert module)
  let olean ← findOLean module
  unless ← olean.pathExists do
    throw <| IO.userError s!"object file '{olean}' of module {module} does not exist"
  let (data, _) ← readModuleData olean
  if data.isModule then
    throw <| IO.userError s!"{module} is in the module system; its other .olean parts are not covered"
  let imports := data.imports.map (·.module)
  IO.println s!"{module}\t{olean}\t{" ".intercalate (imports.toList.map (·.toString))}"
  for i in imports do visit package seen i

def main (args : List String) : IO UInt32 := do
  let package :: roots := args | throw <| IO.userError "usage: module_graph PACKAGE ROOT..."
  initSearchPath (← findSysroot)
  let seen ← IO.mkRef ({} : NameSet)
  for root in roots do
    if root.endsWith ".lean" then
      let header ← parseImports' (← IO.FS.readFile root) root
      for i in header.imports do visit package.toName seen i.module
    else
      visit package.toName seen root.toName
  return 0
