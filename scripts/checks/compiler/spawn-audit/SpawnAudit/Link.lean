import Lean.Data.Json
import Lean.Setup
import Lake.Build.Trace
import Lake.Build.ModuleArtifacts
import Lake.Config.InstallPath

open Lean System

namespace ConcreteAudit

private def readResponse (contents : String) : Except String (Array String) := do
  let lines := (contents.splitOn "\n").dropLast
  unless contents.endsWith "\n" && !lines.isEmpty do throw "malformed link response"
  lines.toArray.mapM fun line => do
    let arg ← (Json.parse line >>= Json.getStr?).mapError fun _ => "malformed link argument"
    let escaped := arg.foldl (init := "") fun s c =>
      if c == '\\' || c == '"' then s.push '\\' |>.push c else s.push c
    unless line == s!"\"{escaped}\"" do throw "noncanonical link argument"
    return arg

/-- Lake puts the project objects first. Everything afterward must be the exact linker
arguments from the pinned Lean installation and packaging profile. -/
def checkResponse (args : Array String) (objects : Array FilePath) (flags : Array String) :
    Except String Unit := do
  let seen := args.takeWhile (! ·.startsWith "-")
  let expected := objects.foldl (fun (result : Std.HashSet String) path =>
    result.insert path.toString) {}
  let actual := Std.HashSet.ofArray seen
  unless seen.size == objects.size && expected.size == objects.size &&
      actual.size == expected.size && seen.all expected.contains do
    throw "linked objects do not correspond one-to-one with audited modules"
  unless args.extract objects.size args.size == flags do
    throw "unexpected non-object link arguments"

/-- Read Lake's real link command and the exact object hashes recorded by that build. -/
private def checkTrace (data : Json) (command : String) (moduleName : Name)
    (exe : FilePath) (objects : Array FilePath) : IO Unit := do
  let part (j : Json) (field : String) := IO.ofExcept (j.getObjVal? field)
  unless (← IO.ofExcept ((← part data "synthetic").getBool?)) == false &&
      (← IO.ofExcept ((← part data "schemaVersion").getStr?)) == "2025-09-10" do
    throw (IO.userError "unsupported Lake executable trace")
  let log ← IO.ofExcept ((← part data "log").getArr?)
  let commands ← log.filterMapM fun entry => do
    let message ← IO.ofExcept ((← part entry "message").getStr?)
    return if message.startsWith ".> " then some message else none
  unless commands == #[command] do throw (IO.userError "unexpected Lake link invocation")
  let digest ← Lake.computeBinFileHash exe
  unless (← IO.ofExcept ((← part data "outputs").getStr?)) == digest.toString do
    throw (IO.userError "executable bytes differ from Lake trace")
  let inputs ← IO.ofExcept ((← part data "inputs").getArr?)
  let child (children : Array Json) (label : String) : IO (Array Json) := do
    let hits := children.filterMap fun j => do
      let fields ← j.getArr?.toOption
      let name ← fields[0]?.bind (·.getStr?.toOption)
      guard (name == label)
      fields[1]?.bind (·.getArr?.toOption)
    let #[hit] := hits | throw (IO.userError s!"missing or ambiguous trace input {label}")
    return hit
  let linkInfo ← child inputs s!"{moduleName}:linkInfo"
  let entries ← child linkInfo "Module.moreLinkObjs"
  unless entries.size == objects.size do throw (IO.userError "unexpected Lake link object count")
  for (entry, object) in entries.zip objects do
    let (path, hash) ← IO.ofExcept (fromJson? (α := String × String) entry)
    let digest ← Lake.computeBinFileHash object
    unless path == object.toString && hash == digest.toString do
      throw (IO.userError s!"linked object order or bytes differ from Lake trace: {object}")

/-- Reconcile the object with the same Lean compile that produced the audited artifacts.
The C output is identified by Lake's hash in the object trace. Its bytes need no parsing. -/
def verifyModule (name : Name) (olean object : FilePath) : IO (ImportArtifacts × Array FilePath) := do
  let leanTrace := olean.withExtension "trace"
  let objectTrace := object.addExtension "trace"
  let readTrace (path : FilePath) : IO Json := do
    let trace ← IO.ofExcept (Json.parse (← IO.FS.readFile path))
    unless (trace.getObjValAs? Bool "synthetic").toOption == some false &&
        (trace.getObjValAs? String "schemaVersion").toOption == some "2025-09-10" do
      throw (IO.userError s!"unsupported module artifact trace {path}")
    return trace
  let leanBuild ← readTrace leanTrace
  let outputs ← IO.ofExcept (leanBuild.getObjValAs? Lake.ModuleOutputDescrs "outputs")
  let oleanParts := outputs.oleanParts.map fun a => (olean.withExtension a.ext, a.hash)
  let irParts := (outputs.irSig?.toArray ++ outputs.ir?.toArray).map fun a =>
    (olean.withExtension a.ext, a.hash)
  unless if outputs.isModule then oleanParts.size == 3 && irParts.size == 2
      else oleanParts.size == 1 && irParts.isEmpty do
    throw (IO.userError s!"incomplete compiler IR or initializer record for {name}")
  for (path, hash) in oleanParts ++ irParts do
    unless (← Lake.computeBinFileHash path) == hash do
      throw (IO.userError s!"compiled module bytes differ from Lake trace: {path}")
  let build ← readTrace objectTrace
  let built ← IO.ofExcept (build.getObjValAs? Lake.ArtifactDescr "outputs")
  unless (← Lake.computeBinFileHash object) == built.hash do
    throw (IO.userError s!"object bytes differ from compilation trace: {object}")
  let inputs ← IO.ofExcept (build.getObjValAs? (Array Json) "inputs")
  let cFile := FilePath.mk ((object.toString.dropEnd ".o.export".length).toString)
  let expected := toJson (cFile.toString, outputs.c.hash.toString)
  unless inputs.any (fun input => match input.getArr? with
    | .ok #[.str label, .arr children] => label == s!"{name}:c" && children.contains expected
    | _ => false) do
    throw (IO.userError s!"object compiler input differs from Lean output trace: {object}")
  return (⟨#[oleanParts.map Prod.fst, irParts.map Prod.fst]⟩, #[leanTrace, objectTrace])

private def linkControls (args : Array String) (objects : Array FilePath) (flags : Array String) :
    IO Unit := do
  let check (label message : String) (args : Array String) := do
    let .error error := checkResponse args objects flags
      | throw (IO.userError s!"link control accepted {label}")
    unless error == message do throw (IO.userError s!"link control {label} failed with {error}")
    IO.println s!"ok   link control: {label}"
  for extra in ["-lconcrete-extra", "-Wl,-rpath,/tmp/concrete-extra", "@/tmp/second.rsp"] do
    check extra "unexpected non-object link arguments" (args.push extra)
  let extra := (← IO.currentDir) / ".lake/spawn-audit/ir/AuditSpawn.c.o.export"
  unless ← extra.pathExists do throw (IO.userError "missing compiled audit-tool object for link control")
  check "object without audited module" "linked objects do not correspond one-to-one with audited modules"
    (#[extra.toString] ++ args)

def verifyLink (moduleName : Name) (sysroot exe : FilePath) (objects : Array FilePath)
    (glibcStatic : Option FilePath) (runControls := false) : IO (Array FilePath) := do
  let install ← Lake.LeanInstall.get sysroot (collocated := true)
  let rsp := exe.addExtension "rsp"
  let trace := exe.addExtension "trace"
  let args ← IO.ofExcept (readResponse (← IO.FS.readFile rsp))
  let packageFlags := glibcStatic.toArray.flatMap fun path =>
    #["-static-pie", s!"-L{path}"]
  let flags := packageFlags ++ #["-L", install.leanLibDir.toString] ++ install.ccLinkStaticFlags
  IO.ofExcept (checkResponse args objects flags)
  let data ← IO.ofExcept (Json.parse (← IO.FS.readFile trace))
  checkTrace data s!".> {install.cc} -o {exe} @{rsp}" moduleName exe
    ((args.take objects.size).map FilePath.mk)
  if runControls then linkControls args objects flags
  return #[trace, rsp, exe]

def writeAuditRecord (exe : FilePath) (files : Array FilePath) : IO Unit := do
  let mut record := #[]
  for file in files do
    let result ← IO.Process.output { cmd := "sha256sum", args := #[file.toString] }
    unless result.exitCode == 0 do throw (IO.userError s!"hashing {file}: {result.stderr}")
    record := record.push result.stdout
  IO.FS.writeFile (exe.addExtension "audit.sha256") (String.join record.toList)

end ConcreteAudit
