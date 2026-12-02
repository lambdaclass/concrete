import Lean.Elab.ParseImportsFast

/-!
The import graph of the workspace's own modules, as Lean resolves them: for every module reachable
from the roots whose `.olean` `LEAN_PATH` selects inside one of the LIBRARIES directories, that
`.olean` and the imports recorded in it. Modules found elsewhere (the toolchain, dependency
packages) are neither printed nor followed: they are built once and never change.

Usage: `lean --run scripts/checks/lib/module_graph.lean LIBRARIES ROOT...`, where LIBRARIES is a
list of absolute directories separated by the platform's search-path separator and a ROOT is a
module name or a `.lean` file whose header supplies the roots. Prints one line per `.lean` root,
`@root<TAB>FILE<TAB>IMPORT IMPORT ...` (every import of its header, workspace or not), then one line
per module, `MODULE<TAB>OLEAN<TAB>IMPORT IMPORT ...`, in the order the modules are first reached.

The graph is read from the `.olean` files, not from the sources, so it describes what Lean will
load; scripts/checks/lib/mutant_build.py uses it to rebuild a changed module's dependents, in every
library of the workspace, and to check that no loaded `.olean` was built against a module that has
since been rebuilt. A module in Lean's module system has further `.olean` parts that this graph
does not cover, so it is refused.

It imports only what it uses (`parseImports'` and, through it, the search path and `.olean`
reader): every mutation leg runs it once per variant under the leg's per-process memory budget,
and `import Lean` alone needs about 1.6 GB to elaborate, about 0.64 GB for this import.
-/

open Lean

def inside (libraries : List System.FilePath) (olean : System.FilePath) : Bool :=
  libraries.any fun library =>
    let directory := library.toString
    let directory := if directory.endsWith "/" then directory else directory ++ "/"
    (olean.toString.dropPrefix? directory).isSome

partial def visit (libraries : List System.FilePath) (seen : IO.Ref NameSet) (module : Name) : IO Unit := do
  if (← seen.get).contains module then return
  seen.modify (·.insert module)
  let olean ← findOLean module
  unless inside libraries olean do return
  unless ← olean.pathExists do
    throw <| IO.userError s!"object file '{olean}' of module {module} does not exist"
  let (data, _) ← readModuleData olean
  if data.isModule then
    throw <| IO.userError s!"{module} is in the module system; its other .olean parts are not covered"
  let imports := data.imports.map (·.module)
  IO.println s!"{module}\t{olean}\t{" ".intercalate (imports.toList.map (·.toString))}"
  for i in imports do visit libraries seen i

def main (args : List String) : IO UInt32 := do
  let libraries :: roots := args | throw <| IO.userError "usage: module_graph LIBRARIES ROOT..."
  let libraries := System.SearchPath.parse libraries
  if libraries.isEmpty || libraries.any (!·.isAbsolute) then
    throw <| IO.userError s!"LIBRARIES must name absolute directories: {libraries}"
  initSearchPath (← findSysroot)
  let seen ← IO.mkRef ({} : NameSet)
  for root in roots do
    if root.endsWith ".lean" then
      let header ← parseImports' (← IO.FS.readFile root) root
      IO.println s!"@root\t{root}\t{" ".intercalate (header.imports.toList.map (·.module.toString))}"
      for i in header.imports do visit libraries seen i.module
    else
      visit libraries seen root.toName
  return 0
