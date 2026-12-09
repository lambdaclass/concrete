import Lean

open Lean

-- Read each source module's own kernel declarations. In particular, an equation
-- theorem can be realized by several modules and attributed to just one on import.
def readDeclarations (moduleName : Name) : IO ModuleData := do
  let path ← findOLean moduleName
  let (data, _) ← readModuleData path
  if !data.isModule then return data
  let parts ← readModuleDataParts #[path, OLeanLevel.server.adjustFileName path,
    OLeanLevel.private.adjustFileName path]
  let some (privateData, _) := parts[2]?
    | throw (IO.userError s!"missing private declarations for {moduleName}")
  return privateData

-- Same interchange encoding as the stream reader, but no environment is imported.
def encode : Name → String
  | .anonymous => ""
  | .str p s => encode p ++ s!"s{s.utf8ByteSize}:{s}"
  | .num p n => encode p ++ s!"n{n}:"

def checkControlCharacters (s : String) : IO Unit := do
  if s.toList.any (fun c => c.toNat < 32 || c.toNat == 127) then
    throw (IO.userError "control character in anchor name")

def checkedName (s : String) : IO Name := do
  let some n := Syntax.decodeNameLit ("`" ++ s)
    | throw (IO.userError s!"invalid anchor name {s}")
  checkControlCharacters (encode n)
  return n

def main (args : List String) : IO Unit := do
  let [names, modules] := args | throw (IO.userError "usage: export_anchors NAMES MODULES")
  initSearchPath (← findSysroot)
  for line in ← IO.FS.lines names do
    IO.println s!"\t{encode (← checkedName line)}"
  for moduleLabel in ← IO.FS.lines modules do
    let data ← readDeclarations (← checkedName moduleLabel)
    let mut count := 0
    for ci in data.constants do
      let .thmInfo thm := ci | continue
      let name := encode thm.name
      checkControlCharacters name
      IO.println s!"{moduleLabel}\t{name}"
      count := count + 1
    IO.println s!"{moduleLabel}\tdone:{count}"
