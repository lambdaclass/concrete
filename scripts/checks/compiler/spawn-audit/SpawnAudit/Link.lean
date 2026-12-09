import Lean.Data.Json
import Lean.Setup
import Lake.Build.Trace
import Lake.Build.ModuleArtifacts
import Lake.Config.InstallPath
import Lake.Util.Proc
import Lake.Util.NativeLib
import Concrete.Artifact.Sha256

open Lean System

namespace ConcreteAudit

private def digestHex (stream : Concrete.Artifact.Sha256.Stream) : IO String := do
  let some bytes := stream.finish | throw (IO.userError "file exceeds SHA-256 length limit")
  let hex := "0123456789abcdef".toList.toArray
  return bytes.data.foldl (fun s b => s.push hex[b.toNat / 16]! |>.push hex[b.toNat % 16]!) ""

private def hashFile (path : FilePath) : IO String := do
  let handle ← IO.FS.Handle.mk path .read
  let mut stream := Concrete.Artifact.Sha256.Stream.empty
  repeat
    let chunk ← handle.read (64 * 1024)
    if chunk.isEmpty then break
    stream := stream.update chunk
  digestHex stream

private def receiptPath (exe : FilePath) : FilePath := exe.addExtension "link-receipt.json"

private def driverContextVar := "CONCRETE_AUDIT_DRIVER"

private structure DriverContext where
  cc : String
  target : String
  leanLibDirs : List FilePath
  leanCc : Option String
  previousContext : Option String
  deriving FromJson, ToJson

private def recordingEnv (cc target : String) (leanLibDirs : List FilePath)
    (leanCc : Option String) : IO (Array (String × Option String)) := do
  let context : DriverContext := ⟨cc, target, leanLibDirs, leanCc, ← IO.getEnv driverContextVar⟩
  return #[("LEAN_CC", some (← IO.appPath).toString),
    (driverContextVar, some (toJson context).compress)]

private def loaderPathDiagnostic :=
  s!"{Lake.sharedLibPathEnvVar} contains a Lean shared-library directory"

private def sysrootControlDiagnostic := "Lake reported a Lean sysroot containing a control character"

/-- Ask the same Lake command used for the build to report its selected Lean.
An empty project directory keeps the probe independent of workspace configuration.
Only the build subprocess gets the recorder's compiler override, which does not
affect installation discovery. -/
private def lakeInstall
    (env : Array (String × Option String) := #[]) : IO Lake.LeanInstall :=
  IO.FS.withTempDir fun dir => do
    let result ← IO.Process.output {
      cmd := "lake", args := #["-d", dir.toString, "env", "env", "-0"], env
    }
    unless result.exitCode == 0 do
      throw (IO.userError s!"Lake installation discovery failed: {result.stderr}")
    let malformed := IO.userError "Lake reported a malformed environment"
    let "" :: records := (result.stdout.splitOn (String.singleton (Char.ofNat 0))).reverse
      | throw malformed
    let mut roots : List String := []
    for record in records do
      let key := record.takeWhile (· != '=')
      let some value := record.dropPrefix? (key.toString ++ "=") | throw malformed
      if key.isEmpty then throw malformed
      if key.toString == "LEAN_SYSROOT" then roots := value.toString :: roots
    let [root] := roots | throw (IO.userError "Lake did not report exactly one Lean sysroot")
    if String.contains root (fun (c : Char) => c.toNat < 32 ||
        (127 ≤ c.toNat && c.toNat ≤ 159)) then
      throw (IO.userError sysrootControlDiagnostic)
    let sysroot := FilePath.mk root
    unless sysroot.isAbsolute do throw (IO.userError "Lake reported a non-absolute Lean sysroot")
    Lake.LeanInstall.get sysroot (collocated := true)

private def checkLoaderPath (leanLibDirs : List FilePath) : IO Unit := do
  let path ← Lake.getSearchPath Lake.sharedLibPathEnvVar
  -- The Linux loader also accepts semicolons as separators.
  let path := if Platform.isLinux then path.flatMap fun dir =>
    (dir.toString.splitOn ";").map FilePath.mk else path
  for dir in path do
    let resolved ← (IO.FS.realPath (if dir.toString.isEmpty then "." else dir)).toBaseIO
    match resolved with
    | .ok canonical =>
      if leanLibDirs.contains canonical then
        throw (IO.userError loaderPathDiagnostic)
    | .error (.noFileOrDirectory ..) => pure ()
    | .error error => throw error

/-- Start the recorded build from the caller of `lake lean`. Lake's
`prepareLeanCommand` augments the elaborator's environment with Lean's shared
library path (`DYLD_LIBRARY_PATH` on macOS), which can load Lean's LLVM into Nix
clang if a build is started from the elaborator. Lake's `compileO` inherits the
build environment, and `compileExe` may also set `MACOSX_DEPLOYMENT_TARGET`.
Check the inherited loader path, then reverse only the recorder's overrides.
For the audited link, snapshot Lake's response bytes and record their digest
and the executable's digest after the driver succeeds. -/
def runCompiler (args : List String) : IO UInt32 := do
  let some encoded ← IO.getEnv driverContextVar
    | throw (IO.userError "usage: audit-spawn ROOT | build TARGET")
  let context : DriverContext ← IO.ofExcept (Json.parse encoded >>= fromJson?)
  checkLoaderPath context.leanLibDirs
  let invoke := fun args => do
    let child ← IO.Process.spawn {
      cmd := context.cc
      args
      env := #[("LEAN_CC", context.leanCc), (driverContextVar, context.previousContext)]
    }
    child.wait
  if let ["-o", path, response] := args then
    let exe := FilePath.mk path
    if exe.fileName == context.target then
      let rsp := exe.addExtension "rsp"
      unless response == s!"@{rsp}" do throw (IO.userError "unexpected Lake driver arguments")
      let receipt := receiptPath exe
      if ← receipt.pathExists then IO.FS.removeFile receipt
      let bytes ← IO.FS.readBinFile rsp
      let snapshot := exe.addExtension s!"audit-{← IO.monoNanosNow}.rsp"
      try
        let handle ← IO.FS.Handle.mk snapshot .writeNew
        handle.write bytes
        handle.flush
        let status ← invoke #["-o", path, s!"@{snapshot}"]
        if status != 0 then return status
        let responseHash ← digestHex (Concrete.Artifact.Sha256.Stream.empty.update bytes)
        IO.FS.writeFile receipt (toJson (responseHash, ← hashFile exe)).compress
        return 0
      finally
        IO.FS.removeFile snapshot
  invoke args.toArray

/-- Force Lake to link the target through the recording driver, retaining its
normal module/object build, response generation and trace production. -/
def buildAudited (target : String) (options extraTargets : Array String) : IO Unit := do
  unless target == "concrete" || target == "packaged-concrete" do
    throw (IO.userError s!"unknown audited executable {target}")
  let install ← lakeInstall
  let leanLibDirs ← install.sharedLibPath.mapM IO.FS.realPath
  checkLoaderPath leanLibDirs
  let leanCc ← IO.getEnv "LEAN_CC"
  let some cc := leanCc <|> (← IO.getEnv "CONCRETE_SLICE0_CLANG")
    | throw (IO.userError "missing pinned compiler for audited build")
  let exe := FilePath.mk ".lake/build/bin" / target
  for path in #[exe, receiptPath exe, exe.addExtension "trace"] do
    if ← path.pathExists then IO.FS.removeFile path
  let status ← (← IO.Process.spawn {
    cmd := "lake"
    args := #["--no-cache", "--fail-fast"] ++ options ++ #["build", target] ++ extraTargets
    env := ← recordingEnv cc target leanLibDirs leanCc
  }).wait
  unless status == 0 && (← receiptPath exe |>.pathExists) do
    throw (IO.userError s!"Lake did not produce a recorded link for {target}")

/-- Compare the actual environments of a direct and a forwarded driver process.
Treat the loader path as inherited input and the deployment target as Lake's
per-command override. Compare in memory so unrelated environment values stay out
of logs and reproducible audit records. -/
def checkDriverEnvironment : IO Unit := do
  let install ← lakeInstall
  let leanLibDirs ← install.sharedLibPath.mapM IO.FS.realPath
  checkLoaderPath leanLibDirs
  let loaderPath := "/concrete-audit-nonexistent"
  let inherited := #[(Lake.sharedLibPathEnvVar, some loaderPath)]
  let command := #[("MACOSX_DEPLOYMENT_TARGET", some "99.0")]
  let probe := fun cmd env => do
    let result ← IO.Process.output { cmd, env, args := #["-0"] }
    unless result.exitCode == 0 do throw (IO.userError "driver environment probe failed")
    return (result.stdout.splitOn (String.singleton (Char.ofNat 0))).toArray.qsort (· < ·)
  let probeCmd := "env"
  let recorder ← IO.appPath
  for leanCc in [none, some probeCmd] do
    let direct ← probe probeCmd (inherited ++ command ++ #[("LEAN_CC", leanCc)])
    unless direct.contains s!"{Lake.sharedLibPathEnvVar}={loaderPath}" do
      throw (IO.userError "direct driver did not receive the loader path control")
    let recorderEnv := (← recordingEnv probeCmd "concrete" leanLibDirs leanCc) ++ command
    let recorded ← probe recorder.toString (recorderEnv ++ inherited)
    unless direct == recorded do
      throw (IO.userError "recorded driver environment differs from direct invocation")
    let augmented ← probe recorder.toString (recorderEnv ++
      #[(Lake.sharedLibPathEnvVar, some s!"/concrete-audit-added:{loaderPath}")])
    unless augmented != direct do
      throw (IO.userError "driver environment comparison missed an added loader path")
  IO.println "ok   recorded driver preserves the direct compiler environment and detects loader path drift"

  -- Use the same build command as Gate 9, with scratch outputs to check rejection
  -- before any output removal. A different spelling also exercises canonicalization.
  IO.FS.withTempDir fun cwd => do
    let exe := cwd / ".lake/build/bin/concrete"
    IO.FS.createDirAll (cwd / ".lake/build/bin")
    let outputs := #[exe, receiptPath exe, exe.addExtension "trace"]
    for path in outputs do IO.FS.writeFile path "loader control"
    let reject (label diagnostic : String) (child : IO.Process.SpawnArgs) := do
      let result ← IO.Process.output child
      unless result.exitCode == 1 && result.stdout.isEmpty &&
          (result.stderr.splitOn "\n").contains s!"uncaught exception: {diagnostic}" do
        throw (IO.userError s!"{label} did not report {diagnostic}: {result.stderr}")
      IO.println s!"ok   {label}"
    -- Give the fallback installation distinct, existing library directories so
    -- guarding the fallback would miss the collocated installation's path.
    let alternate := cwd / "alternate-lean"
    for dir in (← Lake.LeanInstall.get alternate (collocated := true)).sharedLibPath do
      IO.FS.createDirAll dir
    let override := #[("LEAN_SYSROOT", some alternate.toString), ("LAKE_OVERRIDE_LEAN", none)]
    unless (← lakeInstall override).sysroot == install.sysroot do
      throw (IO.userError "loader control requires a collocated Lake and Lean")
    reject "recorded build with a different LEAN_SYSROOT rejects Lean's loader path" loaderPathDiagnostic {
      cmd := recorder.toString, args := #["build", "concrete"], cwd
      env := override ++ #[("LEAN_CC", some probeCmd),
        (Lake.sharedLibPathEnvVar, some (install.systemLibDir / ".").toString)]
    }
    let newlineRoot := alternate.toString ++ "\ncontinued"
    IO.FS.createDirAll newlineRoot
    reject "recorded build rejects a newline in LEAN_SYSROOT" sysrootControlDiagnostic {
      cmd := recorder.toString, args := #["build", "concrete"], cwd
      env := #[("LEAN_SYSROOT", some newlineRoot), ("LAKE_OVERRIDE_LEAN", some "true"),
        ("LEAN_CC", some probeCmd), (Lake.sharedLibPathEnvVar, none)]
    }
    -- The gate's own entry point (`audit-spawn build concrete`), started inside the environment
    -- Lake prepares for its subprocesses. No loader path is planted: Lake supplies it. `cwd` has
    -- no lakefile, so `lake env` takes `Lake.Env.vars`, whose loader path is Lean's
    -- `sharedLibPath` followed by the initial one; `lake lean` uses `Workspace.augmentedEnvVars`,
    -- which inserts the workspace's library directories between the two. Both start with Lean's
    -- library directories, the entries `checkLoaderPath` rejects. This control shows the
    -- rejection fires on the loader path Lake really sets, so the guard rejects the build if the
    -- gate's launch moves back under Lake; it does not observe how the gate launches the
    -- recorder, which the gate's "recorded development link" step covers.
    reject "recorded build started under lake env rejects Lean's loader path" loaderPathDiagnostic {
      cmd := "lake", args := #["-d", cwd.toString, "env", recorder.toString, "build", "concrete"], cwd
      env := #[("LEAN_CC", some probeCmd), (Lake.sharedLibPathEnvVar, none),
        (driverContextVar, none)]
    }
    for path in outputs do
      unless (← IO.FS.readFile path) == "loader control" do
        throw (IO.userError "recorded build touched outputs before rejecting Lean's loader path")
    reject "recorded driver under lake env rejects Lean's loader path" loaderPathDiagnostic {
      cmd := "lake", args := #["-d", cwd.toString, "env", recorder.toString, "-0"]
      env := (← recordingEnv probeCmd "concrete" leanLibDirs none) ++
        #[(Lake.sharedLibPathEnvVar, none)]
    }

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

private def checkCommand (data : Json) (allowed : Array String) (diagnostic : String) :
    IO Unit := do
  let log ← IO.ofExcept (data.getObjValAs? (Array Json) "log")
  let commands ← log.filterMapM fun entry => do
    let message ← IO.ofExcept (entry.getObjValAs? String "message")
    return if message.startsWith ".> " then some message else none
  let #[command] := commands | throw (IO.userError diagnostic)
  unless allowed.contains command do throw (IO.userError diagnostic)

private def checkInput (inputs : Array Json) (name caption : String) (hash : Lake.Hash) : IO Unit := do
  let selected := inputs.filter fun entry =>
    match entry.getArr? with
    | .ok fields =>
      (fields[0]?.bind (·.getStr?.toOption)).any fun label =>
        label == name || label.startsWith (name ++ ": ")
    | .error _ => false
  unless selected == #[toJson (caption, hash.toString)] do
    throw (IO.userError s!"unexpected Lake trace input {name}")

private def checkPureInput {α : Type} [ToString α] [Lake.ComputeHash α Id] (inputs : Array Json)
    (label : String) (value : α) : IO Unit :=
  checkInput inputs label s!"{label}: {value}" (Lake.pureHash value)

private def deploymentTarget : IO (Option String) := do
  if Platform.isOSX then
    return some ((← IO.getEnv "MACOSX_DEPLOYMENT_TARGET").getD "99.0")
  return none

/-- Read Lake's real link command and the exact object hashes recorded by that build. -/
private def checkTrace (data : Json) (command : String) (moduleName : Name)
    (exe : FilePath) (objects : Array FilePath) (moduleFlags : Array String)
    (deployment : Option String) : IO Unit := do
  unless (data.getObjValAs? Bool "synthetic").toOption == some false &&
      (data.getObjValAs? String "schemaVersion").toOption == some "2025-09-10" do
    throw (IO.userError "unsupported Lake executable trace")
  checkCommand data #[command] "unexpected Lake link invocation"
  let digest ← Lake.computeBinFileHash exe
  unless (← IO.ofExcept (data.getObjValAs? String "outputs")) == digest.toString do
    throw (IO.userError "executable bytes differ from Lake trace")
  let inputs ← IO.ofExcept (data.getObjValAs? (Array Json) "inputs")
  let child (children : Array Json) (label : String) : IO (Array Json) := do
    let hits := children.filterMap fun j => do
      let #[name, entries] ← j.getArr?.toOption | none
      guard (name == .str label)
      entries.getArr?.toOption
    let #[hit] := hits | throw (IO.userError s!"missing or ambiguous trace input {label}")
    return hit
  checkPureInput inputs "LeanExe.exeOnlyLinkArgs" (#[] : Array String)
  if let some version := deployment then
    checkPureInput inputs "MACOSX_DEPLOYMENT_TARGET" version
  let linkInfo ← child inputs s!"{moduleName}:linkInfo"
  checkPureInput linkInfo "Module.moreLinkArgs" moduleFlags
  checkInput linkInfo "Module.moreLinkLibs" "Module.moreLinkLibs" Lake.Hash.nil
  let entries ← child linkInfo "Module.moreLinkObjs"
  unless entries.size == objects.size do throw (IO.userError "unexpected Lake link object count")
  for (entry, object) in entries.zip objects do
    let (path, hash) ← IO.ofExcept (fromJson? (α := String × String) entry)
    let digest ← Lake.computeBinFileHash object
    unless path == object.toString && hash == digest.toString do
      throw (IO.userError s!"linked object order or bytes differ from Lake trace: {object}")

/-- Reconcile the object with the same Lean compile that produced the audited artifacts.
The C output is identified by Lake's hash in the object trace. Its bytes need no parsing. -/
def verifyModule (install : Lake.LeanInstall) (name : Name) (olean object : FilePath) : IO (ImportArtifacts × Array FilePath) := do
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
  let flags := #["-O3", "-DNDEBUG", "-DLEAN_EXPORTING"]
  checkPureInput inputs "traceArgs" flags
  let compileCommand (compiler : FilePath) (ccFlags : Array String) :=
    Lake.mkCmdLog {
      cmd := compiler.toString
      args := #["-c", "-o", object.toString, cFile.toString, "-I", install.includeDir.toString] ++
        ccFlags ++ flags
    }
  checkCommand build #[compileCommand install.cc install.ccFlags,
    compileCommand (← IO.appPath) install.cFlags] s!"unexpected object compilation arguments: {object}"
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

private def readReceipt (receipt : FilePath) : IO (String × String) :=
  return ← IO.ofExcept <| Json.parse (← IO.FS.readFile receipt) >>= fromJson?

private def verifyLinkInputs (moduleName : Name) (install : Lake.LeanInstall) (exe receipt : FilePath)
    (objects : Array FilePath) (packageFlags : Array String) : IO (Array String) := do
  let rsp := exe.addExtension "rsp"
  let trace := exe.addExtension "trace"
  let bytes ← IO.FS.readBinFile rsp
  let (responseHash, exeHash) ← readReceipt receipt
  unless responseHash == (← digestHex (Concrete.Artifact.Sha256.Stream.empty.update bytes)) &&
      exeHash == (← hashFile exe) do
    throw (IO.userError "link response or executable differs from the producer record")
  let some contents := String.fromUTF8? bytes | throw (IO.userError "link response is not UTF-8")
  let args ← IO.ofExcept (readResponse contents)
  let flags := packageFlags ++ #["-L", install.leanLibDir.toString] ++ install.linkStaticFlags
  IO.ofExcept (checkResponse args objects flags)
  let data ← IO.ofExcept (Json.parse (← IO.FS.readFile trace))
  let deployment ← deploymentTarget
  let command := Lake.mkCmdLog {
    cmd := (← IO.appPath).toString
    args := #["-o", exe.toString, s!"@{rsp}"]
    env := deployment.toArray.map fun version => ("MACOSX_DEPLOYMENT_TARGET", some version)
  }
  checkTrace data command moduleName exe ((args.take objects.size).map FilePath.mk)
    packageFlags deployment
  return args

def verifyLink (moduleName : Name) (install : Lake.LeanInstall) (exe : FilePath)
    (objects : Array FilePath) (glibcStatic : Option FilePath) (runControls := false) :
    IO (Array FilePath) := do
  let rsp := exe.addExtension "rsp"
  let packageFlags := glibcStatic.toArray.flatMap fun path => #["-static-pie", s!"-L{path}"]
  let receipt := receiptPath exe
  let args ← verifyLinkInputs moduleName install exe receipt objects packageFlags
  if runControls then
    let flags := packageFlags ++ #["-L", install.leanLibDir.toString] ++ install.linkStaticFlags
    linkControls args objects flags
    let altered := receipt.addExtension s!"control-{← IO.monoNanosNow}"
    let (_, exeHash) ← readReceipt receipt
    let first :: second :: rest := (← IO.FS.readFile rsp).splitOn "\n"
      | throw (IO.userError "response control needs two linked objects")
    let otherResponse := ("\n".intercalate (second :: first :: rest)).toUTF8
    let otherHash ← digestHex (Concrete.Artifact.Sha256.Stream.empty.update otherResponse)
    -- Keep Lake's real response, trace and executable unchanged. Changing just the
    -- receipt's response digest isolates the link-time binding from the object-order check.
    try
      IO.FS.writeFile altered (toJson (otherHash, exeHash)).compress
      let mismatch ← (verifyLinkInputs moduleName install exe altered objects packageFlags).toBaseIO
      let .error error := mismatch | throw (IO.userError "response mismatch control passed")
      unless toString error == "link response or executable differs from the producer record" do
        throw error
      IO.println "ok   link control: response differs from producer record"
    finally
      IO.FS.removeFile altered
  return #[exe.addExtension "trace", rsp, receipt, exe]

def writeAuditRecord (exe : FilePath) (files : Array FilePath) : IO Unit := do
  let mut record := #[]
  for file in files do
    record := record.push (Concrete.Artifact.Sha256.recordLine (← hashFile file) file.toString)
  IO.FS.writeFile (exe.addExtension "audit.sha256") (String.join record.toList)

end ConcreteAudit
