import PolicyHarness

open Lean System Concrete NativePolicy

private def ensure (ok : Bool) (message : String) : IO Unit :=
  unless ok do throw (IO.userError message)

private def has (s part : String) : Bool := (s.splitOn part).length > 1

private def child (cmd : FilePath) (args : Array String) (cwd : FilePath)
    (env : Array (String × String) := environment) : IO IO.Process.Output :=
  harnessChild cmd args cwd env

private def checkedChild (cmd : FilePath) (args : Array String) (cwd : FilePath)
    (env : Array (String × String) := environment) : IO String := do
  checkedOutput (commandContext cmd args cwd) (← child cmd args cwd env)

private def rejected (context : String) (output : IO.Process.Output) (diagnostic : String) : IO Unit :=
  ensure (output.exitCode != 0 && has output.stderr diagnostic)
    s!"{context}: expected rejection '{diagnostic}', received {output.exitCode}: {output.stderr}"

private def dynamicField (line tag : String) : Option String := do
  let [_, body] := line.splitOn tag | none
  let [_, value] := body.splitOn "[" | none
  let [result, _] := value.splitOn "]" | none
  some result

private def elfInterpreter (readelf tool cwd : FilePath) : IO FilePath := do
  let headers ← checkedChild readelf #["--program-headers", tool.toString] cwd
  let [_, entry] := headers.splitOn "Requesting program interpreter: "
    | throw (IO.userError s!"expected one ELF interpreter in {tool}")
  return FilePath.mk (entry.splitOn "]").head!

private structure ElfDynamic where
  needed : List String
  soname : Option String
  rpath : List FilePath
  runpath : Option (List FilePath)
  nodeflib : Bool
  deriving Inhabited

private def elfDynamic (readelf file cwd : FilePath) (checkPath : FilePath → IO Unit) :
    IO ElfDynamic := do
  let table ← checkedChild readelf #["--dynamic-table", file.toString] cwd
  let lines := table.splitOn "\n"
  let field tag := (lines.filterMap (fun line => dynamicField line tag)).head?
  let directories (value : String) : IO (List FilePath) := do
    if value.isEmpty then return []
    (value.splitOn ":").mapM fun directory => do
      ensure (!directory.contains '$') s!"unsupported ELF path token in {file}: {directory}"
      let path := FilePath.mk directory
      checkPath path
      return path
  let runpath ← (field "(RUNPATH)").mapM directories
  let rpath ← if runpath.isSome then pure [] else directories ((field "(RPATH)").getD "")
  return ⟨lines.filterMap (fun line => dynamicField line "(NEEDED)"), field "(SONAME)",
    rpath, runpath, lines.any (fun line => has line "(FLAGS_1)" && has line "NODEFLIB")⟩

private def elfSystemPaths (interp cwd : FilePath) : IO (List FilePath × List String) := do
  let output ← checkedChild interp #["--list-diagnostics"] cwd
  let lines := output.splitOn "\n"
  let value (line : String) : IO String := do
    let [_, raw] := line.splitOn "=\""
      | throw (IO.userError s!"invalid loader diagnostic: {line}")
    IO.ofExcept (Json.parse ("\"" ++ raw) >>= Json.getStr?)
  let one key := do
    let some line := lines.find? (·.startsWith key)
      | throw (IO.userError s!"missing loader diagnostic: {key}")
    value line
  let config := FilePath.mk (← one "path.sysconfdir=")
  discard (IO.ofExcept (storeRoot config))
  for file in ["ld.so.cache", "ld.so.preload"] do
    ensure (!(← (config / file).pathExists)) s!"unexpected loader configuration: {config / file}"
  let defaults ← (lines.filter (·.startsWith "path.system_dirs[")).mapM fun line => do
    let path := FilePath.mk ((← value line).dropEndWhile (· == '/')).toString
    discard (IO.ofExcept (storeRoot path))
    return path
  ensure (!defaults.isEmpty) s!"missing system search directories: {interp}"
  let caps := ((← one "dl_hwcaps_subdirs=").splitOn ":").filter (!·.isEmpty)
  let maskKey := "dl_hwcaps_subdirs_active=0x"
  let some line := lines.find? (·.startsWith maskKey)
    | throw (IO.userError "missing loader hwcaps mask")
  let mut mask := 0
  for digit in (line.drop maskKey.length).toString.toList do
    let some n := "0123456789abcdef".toList.findIdx? (· == digit)
      | throw (IO.userError s!"invalid loader hwcaps mask: {line}")
    mask := mask * 16 + n
  return (defaults, caps.zipIdx.filterMap fun (cap, i) => if mask.testBit i then some cap else none)

/-- Walk the startup dependency graph in glibc load order, with the interpreter
    already mapped. The pinned environment supplies no loader overrides. -/
private def elfLibraries (readelf : FilePath) (tools : Array FilePath) (cwd : FilePath)
    (checkPath : FilePath → IO Unit := fun path => discard (IO.ofExcept (storeRoot path))) :
    IO (Array FilePath) := do
  let mut all : Std.TreeSet String := {}
  for tool in tools do
    let interp ← elfInterpreter readelf tool cwd
    discard (IO.ofExcept (storeRoot interp))
    let loader ← elfDynamic readelf interp cwd checkPath
    let some soname := loader.soname
      | throw (IO.userError s!"missing ELF interpreter SONAME: {interp}")
    let (defaults, caps) ← elfSystemPaths interp cwd
    let realInterp ← IO.FS.realPath interp
    all := all.insert interp.toString |>.insert realInterp.toString
    let mut queue : Array (FilePath × ElfDynamic × List FilePath) :=
      #[(tool, ← elfDynamic readelf tool cwd checkPath, [])]
    let mut loaded : Std.TreeSet String := ({} : Std.TreeSet String).insert soname
      |>.insert interp.toString
    let mut mapped : Std.TreeSet String := ({} : Std.TreeSet String).insert realInterp.toString
      |>.insert (← IO.FS.realPath tool).toString
    let mut index := 0
    while index < queue.size do
      let (current, dynamic, inherited) := queue[index]!
      index := index + 1
      let rpaths := dynamic.rpath ++ inherited
      let directories := dynamic.runpath.getD rpaths ++ (if dynamic.nodeflib then [] else defaults)
      for name in dynamic.needed do
        if loaded.contains name then continue
        ensure (!name.contains '$' && (!name.contains '/' || name.startsWith "/"))
          s!"unsupported ELF dependency name {name} in {current}"
        let paths := if name.startsWith "/" then [FilePath.mk name] else
          directories.flatMap fun dir => (caps.map (fun cap => dir / "glibc-hwcaps" / cap / name))
            ++ [dir / name]
        let some resolved ← paths.findM? (fun path => do return ← path.pathExists)
          | throw (IO.userError s!"unresolved ELF dependency {name} in {current}")
        checkPath resolved
        loaded := loaded.insert name
        let real ← IO.FS.realPath resolved
        if mapped.contains real.toString then continue
        mapped := mapped.insert real.toString
        let next ← elfDynamic readelf resolved cwd checkPath
        if let some soname := next.soname then loaded := loaded.insert soname
        all := all.insert resolved.toString
        queue := queue.push (resolved, next, rpaths)
  return all.toArray.map FilePath.mk

private def elfControls (p : Policy) (readelf patchelf work : FilePath) : IO Unit := do
  let cwd := work / "elf-search"
  let inherited := cwd / "inherited"
  let direct := cwd / "direct"
  IO.FS.createDirAll inherited
  IO.FS.createDirAll direct
  let interp ← elfInterpreter readelf p.clang.identity.path cwd
  let (defaults, _) ← elfSystemPaths interp cwd
  let some libc ← (defaults.map (· / "libc.so.6")).findM? (·.pathExists)
    | throw (IO.userError "expected libc.so.6 in the pinned loader defaults")
  let checkPath (path : FilePath) : IO Unit := do
    unless path.toString.startsWith (cwd.toString ++ "/") do
      discard (IO.ofExcept (storeRoot path))
  let source := cwd / "entry.ll"
  IO.FS.writeFile source "define void @_start() { unreachable }\n"
  let obj := cwd / "entry.o"
  discard ((p.compile cwd source obj).runChecked p)
  let link (out : FilePath) (args : Array String) : IO Unit := do
    discard (checkedChild p.linker.identity.path
      (#["-o", out.toString, obj.toString, "--no-as-needed"] ++ args) cwd)
  -- LLD omits the tag for an empty linker argument. Clear an existing tag instead.
  let emptyRunpath (file : FilePath) : IO Unit := do
    discard (checkedChild patchelf #["--set-rpath", "", file.toString] cwd)
  let exe := cwd / "probe"
  let executable := #["--dynamic-linker", interp.toString]
  let loader ← elfDynamic readelf interp cwd checkPath
  let glibc ← elfDynamic readelf libc cwd checkPath
  link exe (executable ++ #["--enable-new-dtags", "-rpath", direct.toString, libc.toString])
  emptyRunpath exe
  let probe ← elfDynamic readelf exe cwd checkPath
  ensure (probe.runpath == some [] && probe.needed == ["libc.so.6"] &&
    glibc.runpath.isNone && glibc.rpath.isEmpty && loader.soname.any glibc.needed.contains)
    "ELF interpreter control lacks an empty RUNPATH or a transitive interpreter dependency"
  let libs ← elfLibraries readelf #[exe] cwd
  ensure (libs.contains libc && libs.contains interp) "empty RUNPATH lost a pinned library"
  discard (checkedChild interp #["--list", exe.toString] cwd)

  let leaf := "libconcrete-qualify-leaf.so"
  let parent := "libconcrete-qualify-parent.so"
  for dir in [inherited, direct] do
    link (dir / leaf) #["-shared", "-soname", leaf]
  let parentArgs := #["-shared", "-soname", parent, (inherited / leaf).toString]
  link (inherited / parent) parentArgs
  link exe (executable ++ #["--disable-new-dtags", "-rpath", inherited.toString,
    "--allow-shlib-undefined", (inherited / parent).toString])
  for (args, expected) in
      [(#[], inherited), (#["--enable-new-dtags", "-rpath", direct.toString], direct)] do
    link (inherited / parent) (parentArgs ++ args)
    let libs ← elfLibraries readelf #[exe] cwd checkPath
    let listing ← checkedChild interp #["--list", exe.toString] cwd
    ensure (libs.filter (fun path => path.fileName == some leaf) == #[expected / leaf] &&
      has listing s!"{leaf} => {expected / leaf} (")
      s!"incorrect RPATH/RUNPATH precedence for {leaf}: {libs}"
  emptyRunpath (inherited / parent)
  let failure ← try
    discard (elfLibraries readelf #[exe] cwd checkPath)
    pure none
  catch e => pure (some e.toString)
  ensure (failure == some s!"unresolved ELF dependency {leaf} in {inherited / parent}")
    "empty RUNPATH inherited the executable RPATH"
  rejected s!"empty RUNPATH control for {exe} using {interp}"
    (← child interp #["--list", exe.toString] cwd) s!"{leaf}: cannot open shared object file"

private def word (bytes : ByteArray) (offset : Nat) (bigEndian := false) : Nat :=
  (List.range 4).foldl (fun n i =>
    n * 256 + bytes[offset + (if bigEndian then i else 3 - i)]!.toNat) 0

private def darwinLibraries (tools : Array FilePath) : IO (Array FilePath) := do
  let mut paths : Std.TreeSet String := {}
  let mut queue := tools
  let mut index := 0
  while index < queue.size do
    let file := queue[index]!
    index := index + 1
    let bytes ← IO.FS.readBinFile file
    let header (offset : Nat) := word bytes offset
    ensure (bytes.size ≥ 32 && header 0 == 0xfeedfacf && header 4 == 0x0100000c &&
      header 12 == (if index ≤ tools.size then 2 else 6))
      s!"expected a native arm64 Mach-O image: {file}"
    let limit := 32 + header 20
    ensure (limit ≤ bytes.size) s!"truncated load commands: {file}"
    let mut offset := 32
    for _ in [:header 16] do
      ensure (offset + 8 ≤ limit) s!"truncated load command: {file}"
      let cmd := header offset
      let size := header (offset + 4)
      ensure (size ≥ 8 && offset + size ≤ limit) s!"invalid load command extent: {file}"
      if #[0xc, 0x80000018, 0x8000001f, 0x20, 0x80000023].contains cmd then
        ensure (size ≥ 24) s!"truncated dylib command: {file}"
        let nameStart := header (offset + 8)
        ensure (nameStart ≥ 24 && nameStart < size) s!"invalid dylib name offset: {file}"
        let name := (bytes.extract (offset + nameStart) (offset + size)).data
        let some ending := name.findIdx? (· == 0)
          | throw (IO.userError s!"unterminated dylib name: {file}")
        let some path := String.fromUTF8? ⟨name.extract 0 ending⟩
          | throw (IO.userError s!"invalid dylib name: {file}")
        if !(path.startsWith "/usr/lib/" || path.startsWith "/System/Library/Frameworks/") then
          withContext s!"Mach-O dependency of {file}" (discard (IO.ofExcept (storeRoot path)))
          if !paths.contains path then
            paths := paths.insert path
            queue := queue.push (FilePath.mk path)
      offset := offset + size
    ensure (offset == limit) s!"incorrect Mach-O load command size: {file}"
  return paths.toArray.map FilePath.mk

private def flowList (path : FilePath) (fieldName s : String) : IO (List String) := do
  let [_, tail] := s.splitOn "["
    | throw (IO.userError s!"expected TAPI flow sequence for {fieldName} in {path}")
  let [values, _] := tail.splitOn "]"
    | throw (IO.userError s!"unterminated TAPI flow sequence for {fieldName} in {path}")
  return (values.splitOn ",").map (·.trimAscii.toString)

private def stubReexports (path : FilePath) : IO (Array String) := do
  let raw ← IO.FS.readFile path
  let mut paths : Std.TreeSet String := {}
  let some document := (raw.splitOn "--- !tapi-tbd\n")[1]?
    | throw (IO.userError s!"invalid TAPI header: {path}")
  let lines := document.splitOn "\n"
  ensure (lines.any fun line => line.startsWith "tbd-version:" && line.trimAscii.toString.endsWith "4")
    s!"unsupported TAPI version: {path}"
  let reexports := (lines.dropWhile (· != "reexported-libraries:")).drop 1 |>.takeWhile (·.startsWith " ")
  for group in (("\n".intercalate reexports).splitOn "  - targets:").drop 1 do
    let [targets, libraries] := group.splitOn "libraries:"
      | throw (IO.userError s!"unsupported TAPI reexport group: {path}")
    if (← flowList path "targets" targets).contains "arm64-macos" then
      for quoted in ← flowList path "libraries" libraries do
        ensure (quoted.startsWith "'/usr/lib/" && quoted.endsWith ".dylib'")
          s!"unsupported TAPI reexport path {quoted} in {path}"
        paths := paths.insert ((quoted.drop 2).dropEnd 7).toString
  return paths.toArray

private partial def visitSdk (sdk path : FilePath) (seen : Std.TreeSet String) :
    IO (Std.TreeSet String × Array FilePath) := do
  if seen.contains path.toString then return (seen, #[])
  let mut seen := seen.insert path.toString
  let mut files := #[path]
  for name in ← stubReexports path do
    let (visited, children) ← visitSdk sdk (sdk / (name ++ ".tbd")) seen
    seen := visited
    files := files ++ children
  return (seen, files)

private def sdkOrder (sysroot : FilePath) : IO (Array FilePath) := do
  let (_, paths) ← visitSdk sysroot (sysroot / "usr/lib/libSystem.tbd") {}
  ensure (paths.size > 1) s!"TAPI inspection found no reexports in {sysroot / "usr/lib/libSystem.tbd"}"
  return paths

/-- Compare the policy's hexadecimal digests to the Nix graph numerically. Nix uses
    reversed byte significance in its base32 spelling, whereas policy hex uses byte order. -/
private def graphDigests (attrs : Json) (key : String) : IO (Std.TreeMap String Nat) := do
  let alphabet := "0123456789abcdfghijklmnpqrsvwxyz".toList.toArray
  let entries : Array Json ← IO.ofExcept (field attrs key)
  let mut graph : Std.TreeMap String Nat := {}
  for entry in entries do
    let path : String ← IO.ofExcept (field entry "path")
    let digest : String ← IO.ofExcept (field entry "narHash")
    ensure (digest.startsWith "sha256:" && digest.length == 59 && !graph.contains path)
      s!"invalid Nix SHA-256 graph entry: {path}"
    let mut numeric := 0
    for ch in (digest.drop 7).toString.toList do
      let some digit := alphabet.findIdx? (· == ch)
        | throw (IO.userError s!"invalid base32 digit in Nix graph entry: {path}")
      numeric := numeric * 32 + digit
    ensure (numeric < 2^256) s!"oversized digest in Nix graph entry: {path}"
    graph := graph.insert path numeric
  return graph

private def policyDigest (hex : String) : Nat := Id.run do
  let digits := "0123456789abcdef".toList.toArray
  let chars := hex.toList.toArray
  let mut sum := 0
  for i in [:32] do
    let hi := (digits.findIdx? (· == chars[i * 2]!)).getD 0
    let lo := (digits.findIdx? (· == chars[i * 2 + 1]!)).getD 0
    sum := sum + (hi * 16 + lo) * 256^i
  return sum

/-- The freestanding profile's pinned entry object is the policy's own assembly of the Lean-rendered
entry text (`Concrete.NativeEntry.render`), byte for byte. Control: the same text with one stub's
body changed assembles to other bytes, so the comparison reads the text. -/
private def entryControls (p : Policy) (fs : Freestanding) (work : FilePath) : IO Unit := do
  let cwd := work / "entry-object"
  IO.FS.createDirAll cwd
  let pinned ← readPinned fs.entry
  let assemble (stubs : List Concrete.NativeEntry.Stub) (name : String) : IO ByteArray := do
    IO.FS.writeFile (cwd / (name ++ ".s")) (Concrete.NativeEntry.render stubs)
    discard ((p.assemble cwd (FilePath.mk (name ++ ".s")) (FilePath.mk (name ++ ".o"))).runChecked p)
    IO.FS.readBinFile (cwd / (name ++ ".o"))
  ensure ((← assemble Concrete.NativeEntry.aarch64Linux "entry") == pinned)
    "the pinned entry object is not the policy's assembly of the Lean-rendered entry text"
  let changed := Concrete.NativeEntry.aarch64Linux.map fun s =>
    if s.name == "abort" then { s with body := [.word Concrete.NativeEntry.ret] } else s
  ensure ((← assemble changed "changed") != pinned)
    "entry object control: a changed entry text assembled to the pinned bytes"

private def graphCheck (p : Policy) (attrs : Json) : IO Unit := do
  let native ← graphDigests attrs "nativeClosure"
  let installed ← graphDigests attrs "packageClosure"
  ensure (p.closure.toList.map (fun (path, digest) => (path, policyDigest digest)) == native.toList)
    "policy differs from the native Nix graph"
  for (path, digest) in native.toList do
    ensure (installed.get? path == some digest) s!"installed package is missing native output: {path}"
  -- Check the named entry points against the independently selected output roots. File digests
  -- and real paths are checked by the installed executable before any of these tools are run.
  let roots : Json ← IO.ofExcept (field attrs "qualificationRoots")
  let root (key : String) : IO FilePath := return FilePath.mk (← IO.ofExcept (field roots key))
  let llvm ← root "llvm"
  let revision : String ← IO.ofExcept (field roots "revision")
  ensure (p.clang.identity.path == (← root "clang") / "bin/clang" &&
    p.clang.revision == revision && p.linker.revision == revision && p.objdump.revision == revision)
    "incorrect clang path or LLVM revision"
  let linker := if p.target == .armDarwin then "ld64.lld" else "ld.lld"
  ensure (p.linker.identity.path == (← root "lld") / "bin" / linker) "incorrect linker path"
  ensure (p.objdump.identity.path == llvm / "bin/llvm-objdump") "incorrect objdump path"
  ensure (p.sysroot == (← root "sysroot")) "incorrect native sysroot"
  match p.platform with
  | .armDarwin sdk =>
    ensure (sdk.launcher.path == (← root "coreutils") / "bin/env") "incorrect environment launcher"
    let libs ← darwinLibraries
      #[p.clang.identity.path, p.linker.identity.path, p.objdump.identity.path, sdk.launcher.path]
    ensure (p.runtimeLibraries.map (·.path) == libs)
      s!"policy Mach-O dependency paths differ: expected {libs}, found {p.runtimeLibraries.map (·.path)}"
    let stubs := (← sdkOrder p.sysroot).toList.drop 1 |>.toArray
    ensure (sdk.stubs.map (·.path) == stubs)
      s!"policy differs from the SDK reexport order of {sdk.libSystem.path}"
  | .x86Linux _ | .armLinux _ | .armLinuxFreestanding _ =>
    let some readelf := p.platform.readelf? | throw (IO.userError "Linux policy without an ELF inspector")
    ensure (readelf.identity.path == llvm / "bin/llvm-readelf" && readelf.revision == revision)
      "incorrect ELF inspector"
    let libs ← elfLibraries readelf.identity.path
      #[p.clang.identity.path, p.linker.identity.path, p.objdump.identity.path, readelf.identity.path]
      (← IO.currentDir)
    ensure (p.runtimeLibraries.map (·.path) == libs) "policy differs from the resolved ELF dependency set"
    elfControls p readelf.identity.path (← root "patchelf") (← IO.currentDir)
    if let .armLinuxFreestanding fs := p.platform then
      entryControls p fs (← IO.currentDir)

private def schemaControls (target : Target) (raw : String) : IO Unit := do
  let parsed ← IO.ofExcept (Json.parse raw)
  let obj ← IO.ofExcept parsed.getObj?
  let refuse (j : Json) (diagnostic : String) : IO Unit :=
    match decode target (j.compress ++ "\n") with
    | .error e => ensure (has e diagnostic) s!"unexpected policy decoder rejection: {e}"
    | .ok _ => throw (IO.userError s!"decoder accepted invalid policy: {diagnostic}")
  refuse (.obj (obj.insert "schemaVersion" (toJson (1 : Nat)))) "unsupported native tool policy schema"
  refuse (.obj (obj.insert "target" (.str "unsupported"))) "native tool policy target mismatch"
  refuse (.obj (obj.insert "extra" .null)) "expected fields"
  let platform ← IO.ofExcept (field (α := Json) parsed "platform" >>= Json.getObj?)
  let freestanding := platform.contains "entry"
  refuse (.obj (obj.insert "platform" (.obj (platform.erase
    (if target == .armDarwin then "libSystem" else if freestanding then "readelf" else "crt1")))))
    "expected fields"
  if freestanding then
    let entry ← IO.ofExcept ((Json.obj platform).getObjVal? "entry" >>= Json.getObj?)
    let path : String ← IO.ofExcept (field (.obj entry) "path")
    refuse (.obj (obj.insert "platform" (.obj (platform.insert "entry"
      (.obj (entry.insert "path" (.str (path.replace "/lib/entry.o" "/lib/crt1.o"))))))))
      "invalid entry object input"
  let tool ← IO.ofExcept (field (α := Json) parsed "clang" >>= Json.getObj?)
  let file ← IO.ofExcept (parsed.getObjVal? "clang" >>= (·.getObjVal? "file") >>= Json.getObj?)
  refuse (.obj (obj.insert "clang" (.obj (tool.insert "file"
    (.obj (file.insert "sha256" (.str "invalid"))))))) "invalid file SHA-256"
  refuse (.obj (obj.insert "storeClosure" (Json.mkObj []))) "outside native policy closure"
  refuse (.obj (obj.insert "sysroot" (.str "/nix/store/invalid"))) "noncanonical Nix store path"
  let libraries : Array Json ← IO.ofExcept (field parsed "runtimeLibraries")
  refuse (.obj (obj.insert "runtimeLibraries" (.arr #[]))) "empty runtime library list"
  refuse (.obj (obj.insert "runtimeLibraries" (.arr libraries.reverse)))
    "file paths must be unique and sorted"
  let closure ← IO.ofExcept (parsed.getObjVal? "storeClosure" >>= Json.getObj?)
  let some (root, _) := closure.toList.head? | throw (IO.userError "empty positive control closure")
  refuse (.obj (obj.insert "storeClosure" (.obj (closure.insert root (.str "invalid")))))
    "invalid NAR SHA-256"
  if target != .armDarwin then
    let readelf ← IO.ofExcept ((Json.obj platform).getObjVal? "readelf" >>= Json.getObj?)
    let identity ← IO.ofExcept ((Json.obj readelf).getObjVal? "file" >>= Json.getObj?)
    let path : String ← IO.ofExcept (field (.obj identity) "path")
    let changed := identity.insert "path" (.str (path.replace "/llvm-readelf" "/wrong"))
    let changedTool := readelf.insert "file" (.obj changed)
    refuse (.obj (obj.insert "platform" (.obj (platform.insert "readelf" (.obj changedTool)))))
      "invalid readelf basename"
  ensure ((decode target (raw ++ "\n")).toOption.isNone) "decoder accepted noncanonical JSON"

private def dispatchControls (p : Policy) (work : FilePath) : IO Unit := do
  let job := { p.inspect work "unused" with argv := #["--version"] }
  discard (job.runChecked p)
  let refuse (policy : Policy) (candidate : Job) (diagnostic : String) : IO Unit := do
    let error ← try
      discard (candidate.run policy)
      pure ""
    catch e => pure e.toString
    ensure (error.endsWith diagnostic) s!"expected {diagnostic}, got: {error}"
  for key in ["", "NAME=VALUE"] do
    refuse p { job with env := job.env.push (key, "control") } s!"invalid environment key: {repr key}"
  if let .armDarwin sdk := p.platform then
    let env := #[("LC_ALL", "C"), ("CONCRETE_CONTROL", "one=two")]
    let listing ← checkedChild sdk.launcher.path #[] work env
    let entries := ((listing.splitOn "\n").filter (fun line => !line.isEmpty)).toArray.qsort (· < ·)
    ensure (entries == #["CONCRETE_CONTROL=one=two", "LC_ALL=C"])
      "the launcher changed the requested environment"
    let path := work / "tool=control"
    IO.FS.writeBinFile path (← IO.FS.readBinFile job.executable.identity.path)
    IO.setAccessRights path { user := { read := true, execution := true } }
    let executable := { job.executable with identity := ← identify path }
    let candidate := { job with executable }
    refuse { p with objdump := executable } candidate "environment launcher command path contains '='"

private def duringPublication (cli work : FilePath) (output : String)
    (intervene : FilePath → IO Unit → IO Bool) : IO IO.Process.Output :=
  withContext s!"intervene before publishing {output}" do
    let args := dispatchArgs cli (cleanEnvironmentLauncher.map FilePath.mk)
      #["build", "answer.con", "-o", output, "--backend", "llvm"] work #[]
    let build ← IO.Process.spawn { args with stdin := .piped, stdout := .piped, stderr := .piped }
    let stage := work / s!".concrete-build-{build.pid}-0"
    let stderr ← IO.asTask build.stderr.readToEnd .dedicated
    let reaped ← IO.mkRef false
    try
      let receipt ← build.stdout.getLine
      ensure (receipt.startsWith "language-rules version " && (← stage.isDir) &&
        (← (stage / "llvm.exe").symlinkMetadata).type == .file)
        "installed CLI did not reach the publication barrier"
      if ← intervene stage build.kill then
        build.stdin.putStrLn "publish"
        build.stdin.flush
      let status ← build.wait
      reaped.set true
      return ⟨status, receipt ++ (← build.stdout.readToEnd), ← IO.ofExcept stderr.get⟩
    finally
      unless ← reaped.get do
        if (← build.tryWait).isNone then
          build.kill
          discard build.wait

/-- `cli` is the installed CLI; `control` is the package's publication qualification entry point
(`nix/PackagePublicationControl.lean`: the installed CLI's code with a stdin barrier before rename),
installed in the fixtures output, never as `concrete`. -/
private def checkInstalledPublication (cli control work ln : FilePath)
    (env : Array (String × String)) : IO Unit := do
  IO.FS.createDir (work / "empty")
  IO.FS.createDir (work / "occupied")
  IO.FS.writeFile (work / "occupied/keep") "previous generation"
  IO.FS.writeFile (work / "file") "existing file"
  discard (checkedChild ln #["-s", "missing-target", "dangling"] work #[])
  for path in ["out/", "occupied", "empty", "file", "dangling", "missing/../occupied"] do
    let output ← child cli #["build", "answer.con", "-o", path] work env
    rejected s!"{cli} build into {path}" output s!"output directory exists: {path};"
    ensure (output.exitCode == 2 && output.stdout.isEmpty) s!"occupied output {path} leaked a receipt"
  let absolute := (← IO.FS.realPath work).toString
  let pastRoot := String.join (List.replicate (absolute.splitOn "/").length "../") ++
    (absolute.dropWhile (· == '/')).toString ++ "/occupied"
  let aliases := if ← (work / "OCCUPIED").isDir then ["OCCUPIED"] else []
  for path in [pastRoot, "/" ++ absolute ++ "/occupied"] ++ aliases do
    let output ← child cli #["build", "answer.con", "-o", path] work env
    rejected s!"installed CLI normalized output {path}" output s!"output directory exists: {path};"
    ensure (output.exitCode == 2 && output.stdout.isEmpty) "normalized refusal leaked a receipt"
  let root ← child cli #["build", "answer.con", "-o", "/"] work env
  rejected "installed CLI root output" root "invalid output directory: /"
  ensure (root.exitCode == 2 && root.stdout.isEmpty) "invalid root output leaked a receipt"
  ensure ((← (work / "occupied").readDir).toList.map (·.fileName) == ["keep"] &&
    (← IO.FS.readFile (work / "occupied/keep")) == "previous generation" &&
    (← IO.FS.readFile (work / "file")) == "existing file" &&
    (← (work / "empty").readDir).isEmpty && !(← (work / "missing").pathExists) &&
    (← (work / "dangling").symlinkMetadata).type == .symlink &&
    !(← (work / "dangling").pathExists)) "installed CLI changed an occupied destination"
  -- The installed CLI has no publication barrier: the pre-fix trigger and an empty stdin change
  -- nothing, and the build publishes.
  let unbarred ← child cli #["build", "answer.con", "-o", "unbarred", "--backend", "llvm"] work
    (env.push ("CONCRETE_PUBLICATION_CONTROL", "wait"))
  ensure (unbarred.exitCode == 0 && unbarred.stderr.isEmpty &&
    unbarred.stdout == "language-rules version 0.1\n" &&
    (← (work / "unbarred/llvm.exe").pathExists)) "the installed CLI honored a publication barrier"
  let injected := work / "injected"
  let failure ← duringPublication control work "injected" fun _ _ => do
    IO.FS.createDir injected
    IO.FS.writeFile (injected / "keep") "injected entry"
    return true
  rejected "installed CLI pre-rename destination injection" failure "output directory exists: injected;"
  ensure (failure.exitCode == 2 && failure.stdout.startsWith "language-rules version " &&
    (← injected.readDir).toList.map (·.fileName) == ["keep"] &&
    (← IO.FS.readFile (injected / "keep")) == "injected entry" &&
    (← work.readDir).all (fun entry => !entry.fileName.startsWith ".concrete-build-"))
    "installed CLI failed to clean its validated stage after the pre-rename refusal"
  let staleStage ← IO.mkRef none
  let interrupted ← duringPublication control work "interrupted" fun stage terminate => do
    -- Terminate the actual CLI after allocation. Its stage becomes a sibling of the next build.
    staleStage.set (some stage)
    terminate
    return false
  let some stale ← staleStage.get | throw (IO.userError "missing interrupted stage")
  let names := (← work.readDir).toList.map (·.fileName)
  ensure (interrupted.exitCode != 0 && !(names.contains "interrupted") && (← stale.isDir))
    "installed CLI interruption did not leave an unpublished stage"
  IO.FS.writeFile (stale / "interrupted") "stale generation"
  discard (checkedChild cli #["build", "answer.con", "-o", "interrupted", "--backend", "llvm"] work env)
  ensure ((← (work / "interrupted/llvm.exe").pathExists) &&
    !(← (work / "interrupted/interrupted").pathExists) &&
    (← IO.FS.readFile (stale / "interrupted")) == "stale generation")
    "installed CLI did not publish independently of the interrupted stage"
  IO.FS.removeDirAll stale

/-- `[policy] max-stack-bytes` through the installed CLI, whose target is fixed. On aarch64-linux, on both
backends: the limit equal to the image's bound publishes, with the bound in the stack fact; one byte below
it is refused with the bound and the key's position, publishes nothing, and leaves the generation published
before unchanged. On a target without a final-image checker every limit is refused. An image the checker
does not accept is not among these cases: no program the CLI accepts is known to link one, so
`scripts/checks/compiler/native_image_census.lean` (`stackControls`) damages the image inside the same
publication transaction. -/
private def checkStackLimit (p : Policy) (cli work : FilePath) (env : Array (String × String)) : IO Unit := do
  IO.FS.createDir work
  IO.FS.writeFile (work / "answer.con") "fn main() -> u8 { return 20 + 22; }\n"
  let build (limit : Nat) (backend output : String) : IO IO.Process.Output := do
    IO.FS.writeFile (work / "Concrete.toml")
      s!"language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = {limit}\n"
    child cli #["build", "answer.con", "-o", output, "--backend", backend] work env
  let refused (limit : Nat) (backend display reason : String) : IO Unit := do
    let output ← build limit backend "refused"
    let expected := s!"POLICY: {display} backend: static stack bound {reason} " ++
      "[rule ConcreteSpec.Project.ClauseAccepted@1, Concrete.toml:3:1, bytes 40..55]\n"
    ensure (output.exitCode == 1 && output.stdout.isEmpty && output.stderr == expected)
      s!"installed CLI at the limit {limit} [{backend}]: expected exit 1 and '{expected}', received {output.exitCode}: {output.stderr}"
    ensure ((← work.readDir).all fun entry =>
      entry.fileName != "refused" && !entry.fileName.startsWith ".concrete-build-")
      s!"the stack-policy refusal [{backend}] left a destination or a stage"
  for (backend, display, bound) in [("llvm", "LLVM", 32), ("lcb", "LCB", 64)] do
    if p.target == .armLinux then
      discard (checkedOutput s!"{cli} at the limit equal to the bound" (← build bound backend backend))
      let generation : IO (List (String × ByteArray)) := do
        return (← (← (work / backend).readDir).toList.mapM fun entry =>
          return (entry.fileName, ← IO.FS.readBinFile entry.path)).mergeSort (fun a b => a.1 ≤ b.1)
      let published ← generation
      let fact := String.fromUTF8! ((published.lookup s!"{backend}.stack-fact").getD .empty)
      ensure (has fact s!"\nbound: {bound} bytes\nverdict: within budget\n") s!"unexpected {backend}.stack-fact: {fact}"
      refused (bound - 1) backend display
        s!"{bound} bytes exceeds `policy.max-stack-bytes` = {bound - 1} bytes"
      ensure ((← generation) == published) s!"the stack-policy refusal [{backend}] changed the prior generation"
    else
      -- The compiler names its target; the policy names its Nix system.
      let target := if p.target == .armDarwin then "aarch64-macos" else p.target.name
      refused 8388608 backend display
        s!"not established (no final-image checker for {target}) against `policy.max-stack-bytes` = 8,388,608 bytes"

private def installedControls (p : Policy) (cli control copy redirfd ln : FilePath) (raw : String)
    (work : FilePath) : IO Unit := do
  let startup := work / "startup"
  IO.FS.writeFile startup "echo unexpected-shell-startup >&2\n"
  let poison := environment ++ #[("BASH_ENV", startup.toString), ("ENV", startup.toString),
    ("CONCRETE_SLICE0_CLANG", "/invalid-clang"), ("CONCRETE_SLICE0_REFERENCE_CLANG", "/invalid-clang"),
    ("PATH", "/invalid-path"), ("HOME", "/invalid-home"),
    ("CONCRETE_NATIVE_LAUNCHER", "/invalid-launcher")]
  for args in [#["help"], #["facts"], #["check-native-policy"]] do
    let result ← child cli args work poison
    discard (checkedOutput (commandContext cli args work) result)
    ensure (result.stderr.isEmpty) s!"unexpected CLI diagnostic: {result.stderr}"
  let usage ← child cli #["build", "answer.con", "-o", "out", "--backend", "invalid"] work poison
  ensure (usage.exitCode == 3 && usage.stdout.isEmpty && usage.stderr.startsWith "USAGE: ")
    "the installed CLI did not report the usage refusal"
  for name in ["LD_PRELOAD", "DYLD_INSERT_LIBRARIES"] do
    -- A dynamic ELF loader diagnoses this absent input before it enters Lean.
    let value := if p.target == .armDarwin then "" else "/absent-preload-control"
    let result ← child cli #["--version"] work (poison.push (name, value))
    if p.target == .armDarwin then
      rejected s!"{cli} with loader override {name}" result s!"loader override is present: {name}"
    else
      discard (checkedOutput s!"{cli} with loader override {name}" result)
      ensure result.stderr.isEmpty s!"installed Linux executable consulted {name}: {result.stderr}"
  if let some readelf := p.platform.readelf? then
    let headers ← checkedChild readelf.identity.path #["-l", "-d", "-W", cli.toString] work
    for bad in ["INTERP", "(NEEDED)", "(RPATH)", "(RUNPATH)"] do
      ensure (!has headers bad) s!"installed Linux executable contains {bad}"
  let version ← checkedChild cli #["--version"] work poison
  ensure (version == "0.1.0\n") "incorrect installed Concrete version"
  -- The installed build runs the typed plan through the Lean runner: no shell, no PATH lookup and
  -- no compiler named by the environment. Both images run the fixture's answer.
  IO.FS.writeFile (work / "answer.con") "fn main() -> u8 { return 20 + 22; }\n"
  let build ← child cli #["build", "answer.con", "-o", "out/"] work poison
  discard (checkedOutput s!"{cli} build control" build)
  let replay := work / "installed-replay"
  IO.FS.createDir replay
  IO.FS.writeBinFile (replay / "answer.con") (← IO.FS.readBinFile (work / "answer.con"))
  discard (checkedChild cli #["build", "answer.con", "-o", "out"] replay poison)
  ensure (!has build.stderr "unexpected-shell-startup" && !has build.stdout "unexpected-shell-startup")
    "the installed build entered a shell"
  for backend in ["llvm", "lcb"] do
    let trace := s!"{backend}.trace"
    ensure ((← IO.FS.readBinFile (work / "out" / trace)) ==
      (← IO.FS.readBinFile (replay / "out" / trace)))
      s!"installed {backend} traces differ across build directories"
    for file in [s!"{backend}.exe", s!"{backend}.link.sha256", s!"{backend}.trace", s!"{backend}.stack-fact"] do
      ensure (← (work / "out" / file).pathExists) s!"the installed build did not write {file}"
    let image ← child (work / "out" / s!"{backend}.exe") #[] work poison
    ensure (image.exitCode == 42) s!"the installed {backend} image exited {image.exitCode}"
  checkInstalledPublication cli control work ln poison
  checkStackLimit p cli (work / "stack-limit") poison
  -- Darwin has no /dev/full. A read-only descriptor also makes the receipt write fail.
  let (mode, device) := if ← (FilePath.mk "/dev/full").pathExists then ("-w", "/dev/full")
    else ("-r", "/dev/null")
  let failed ← child redirfd #[mode, "1", device, cli.toString, "build", "answer.con", "-o",
    "failed-receipt", "--backend", "llvm"] work poison
  ensure (failed.exitCode == 2 && failed.stderr.startsWith "TOOL-FAILURE: incomplete (write stdout: ")
    s!"expected installed build stdout failure, received {failed.exitCode}: {failed.stderr}"
  let entries ← work.readDir
  ensure (entries.all fun entry =>
    entry.fileName != "failed-receipt" && !entry.fileName.startsWith ".concrete-build-")
    "installed build left a destination or staging entry after the stdout failure"
  let policyFile := copy / "share/concrete/tool-policy.json"
  let copiedCli := copy / "bin/concrete"
  IO.FS.createDirAll (copy / "bin")
  IO.FS.createDirAll (copy / "share/concrete")
  IO.FS.writeBinFile copiedCli (← IO.FS.readBinFile cli)
  IO.setAccessRights copiedCli { user := { read := true, execution := true } }
  -- The substituted policy still decodes and names the same files. Only the embedded
  -- digest distinguishes it, since the altered revision does not change file checks.
  let parsed ← IO.ofExcept (Json.parse raw >>= Json.getObj?)
  let clang ← IO.ofExcept (Json.parse raw >>= (·.getObjVal? "clang") >>= Json.getObj?)
  let swapped := (Json.obj (parsed.insert "clang" (.obj (clang.insert "revision"
    (.str "substitution-control"))))).compress ++ "\n"
  discard (IO.ofExcept (decode p.target swapped))
  IO.FS.writeFile policyFile swapped
  rejected s!"{copiedCli} with substituted policy {policyFile}"
    (← child copiedCli #["check-native-policy"] work poison) "native tool policy digest mismatch"
  IO.FS.writeFile policyFile raw
  discard (checkedChild copiedCli #["check-native-policy"] work poison)

/-- The pinned ld64.lld emits one SHA-256 CodeDirectory in its ad-hoc superblob. -/
private def codeSignature (image : ByteArray) (start size : Nat) : IO Unit := do
  ensure (size ≥ 112 && start + size == image.size) "invalid Mach-O signature extent"
  let signature := image.extract start (start + size)
  let header (offset : Nat) := word signature offset true
  ensure (header 0 == 0xfade0cc0 && header 4 == size && header 8 == 1 &&
    header 12 == 0 && header 16 == 24) "invalid embedded signature superblob"
  let directory := signature.extract 24 size
  let fieldAt (offset : Nat) := word directory offset true
  ensure (fieldAt 0 == 0xfade0c02 && fieldAt 4 == directory.size &&
    fieldAt 8 == 0x20400 && fieldAt 12 &&& 2 == 2) "invalid ad-hoc CodeDirectory"
  ensure (fieldAt 24 == 0 && fieldAt 32 == start && fieldAt 44 == 0 &&
    fieldAt 48 == 0 && fieldAt 52 == 0 && fieldAt 56 == 0 && fieldAt 60 == 0 &&
    directory[36]! == 32 && directory[37]! == 2 && directory[39]! == 12)
    "unsupported CodeDirectory layout"
  let pageBytes := 4096
  let pages := (start + pageBytes - 1) / pageBytes
  let hashes := fieldAt 16
  ensure (fieldAt 20 == 88 && hashes > 88 && fieldAt 28 == pages &&
    hashes + pages * 32 ≤ directory.size && (directory.extract 88 hashes).data.contains 0)
    "invalid CodeDirectory hash table"
  for i in [:pages] do
    let offset := i * pageBytes
    let some digest := Artifact.Sha256.hashStreaming (image.extract offset (min start (offset + pageBytes)))
      | throw (IO.userError "Mach-O signature page exceeds SHA-256 limit")
    ensure (digest == directory.extract (hashes + i * 32) (hashes + (i + 1) * 32))
      s!"Mach-O signature page hash mismatch: {i}"

private def inspectMachO (image : ByteArray) : IO Unit := do
  let header (offset : Nat) := word image offset
  ensure (image.size ≥ 32 && header 0 == 0xfeedfacf && header 4 == 0x0100000c &&
    header 12 == 2) "expected a thin arm64 Mach-O executable"
  let endOfCommands := 32 + header 20
  ensure (endOfCommands ≤ image.size) "truncated Mach-O load commands"
  let mut offset := 32
  let mut loader := false
  let mut dylib := false
  let mut version := false
  let mut signature := none
  for _ in [:header 16] do
    ensure (offset + 8 ≤ endOfCommands) "truncated Mach-O load command"
    let command := header offset
    let size := header (offset + 4)
    ensure (size ≥ 8 && size % 8 == 0 && offset + size ≤ endOfCommands)
      "invalid Mach-O load command extent"
    match command with
    | 0x0e | 0x0c =>
      let isLoader := command == 0x0e
      ensure (size ≥ (if isLoader then 12 else 24) && !(if isLoader then loader else dylib))
        "invalid or repeated Mach-O loader or library command"
      let nameStart := header (offset + 8)
      let expected := if isLoader then "/usr/lib/dyld" else "/usr/lib/libSystem.B.dylib"
      let name := expected.toUTF8.push 0
      ensure (nameStart ≥ (if isLoader then 12 else 24) && nameStart + name.size ≤ size &&
        image.extract (offset + nameStart) (offset + nameStart + name.size) == name)
        "unexpected Mach-O loader or library"
      if isLoader then loader := true else dylib := true
    | 0x32 =>
      ensure (size ≥ 24 && !version && header (offset + 8) == 1 &&
        header (offset + 12) == macOSDeploymentVersion && header (offset + 16) == macOSDeploymentVersion)
        "unexpected Mach-O build version"
      version := true
    | 0x1d =>
      ensure (size == 16 && signature.isNone) "invalid or repeated LC_CODE_SIGNATURE"
      signature := some (header (offset + 8), header (offset + 12))
    -- Segments, symbol tables, dyld metadata, entry point, function starts and data-in-code.
    | 0x19 | 0x02 | 0x0b | 0x80000022 | 0x80000033 | 0x80000034 |
      0x80000028 | 0x26 | 0x29 => pure ()
    | _ => throw (IO.userError s!"unexpected Mach-O load command: {command}")
    offset := offset + size
  ensure (offset == endOfCommands && loader && dylib && version) "missing required Mach-O commands"
  let some (start, size) := signature | throw (IO.userError "missing LC_CODE_SIGNATURE")
  ensure (start ≥ endOfCommands) "signature overlaps Mach-O load commands"
  codeSignature image start size

private def inspect (p : Policy) (cwd image : FilePath) : IO Unit := do
  let headers ← (p.inspect cwd image).runChecked p
  match p.platform with
  | .x86Linux _ | .armLinux _ | .armLinuxFreestanding _ =>
    for bad in ["INTERP", "DYNAMIC", ".interp", ".dynamic", ".note.gnu.build-id"] do
      ensure (!has headers bad) s!"static ELF contains {bad}"
  | .armDarwin _ =>
    withContext s!"inspect Mach-O image {image}" do
      inspectMachO (← IO.FS.readBinFile image)

private def machoDependencies (data : ByteArray) : IO (Array String) := do
  let mut inputs := #[]
  let mut cursor := 0
  while cursor < data.size do
    let kind := data[cursor]!
    let start := cursor + 1
    cursor := start
    while cursor < data.size && data[cursor]! != 0 do
      cursor := cursor + 1
    ensure (cursor < data.size && #[0, 0x10, 0x11, 0x40].contains kind) "invalid Mach-O dependency record"
    if kind == 0x10 then
      let some name := String.fromUTF8? (data.extract start cursor)
        | throw (IO.userError "invalid UTF-8 in Mach-O dependency record")
      inputs := inputs.push name
    cursor := cursor + 1
  return inputs

private def auditLink (p : Policy) (job : Job) (image : FilePath)
    (objects : Array FilePath) : IO Unit := do
  let dep := image.toString ++ ".deps"
  let inspectArgv := match p.platform with
    | .x86Linux _ | .armLinux _ | .armLinuxFreestanding _ => #["--dependency-file=" ++ dep]
    | .armDarwin _ => #["-dependency_info", dep, "-t"]
  let original ← IO.FS.readBinFile (job.cwd / image)
  let trace ← ({ job with argv := job.argv ++ inspectArgv }).runChecked p
  ensure ((← IO.FS.readBinFile (job.cwd / image)) == original) "dependency auditing changed the image"
  let expected := match p.platform with
    | .armDarwin _ => objects.push (p.sysroot / "usr/lib/libSystem.tbd")
    | .armLinuxFreestanding _ => objects.push (p.sysroot / "lib" / Concrete.NativeEntry.objectName)
    | .x86Linux _ | .armLinux _ =>
      let lib := p.sysroot / "lib"
      #[lib / "crt1.o", lib / "crti.o"] ++ objects ++ #[lib / "libc.a", lib / "crtn.o"]
  match p.platform with
  | .x86Linux _ | .armLinux _ | .armLinuxFreestanding _ =>
    let raw ← IO.FS.readFile (job.cwd / dep)
    let rule := (raw.splitOn "\n\n").head!
    let paths := (rule.splitOn "\n").tail.map fun line =>
      FilePath.mk ((line.replace "\\" "").trimAscii.toString)
    ensure (paths.toArray == expected) "ELF linker consumed different ordered inputs"
    ensure (job.orderedInputs.map Input.path == paths.toArray)
      "ELF linker opened inputs outside the ordered plan"
  | .armDarwin _ =>
    let expected := (objects ++ (← sdkOrder p.sysroot)).map (·.toString)
    let declared ← withContext s!"parse Mach-O link dependencies {job.cwd / dep}" do
      machoDependencies (← IO.FS.readBinFile (job.cwd / dep))
    ensure (declared == expected.qsort (· < ·)) "Mach-O linker consumed different dependencies"
    let opened := ((trace.splitOn "\n").filter (!·.isEmpty)).toArray.map
      (fun line => (line.splitOn "(").head!)
    ensure (opened == expected) "Mach-O linker consumed different ordered inputs"
    ensure (job.orderedInputs.map (·.path.toString) == opened)
      "Mach-O linker opened inputs outside the ordered plan"

/-- The static-musl comparison of a freestanding image (owner decision 2026-12-10, item 1): no input
of the musl policy's sysroot reaches the freestanding link; the musl policy compiles or assembles
the same inputs to the same object bytes and links them with musl's start files and `libc.a`
(audited like every link); and both images, run the same way, exit with the same status and write
the same stdout and stderr. -/
private def compareWithMusl (c : Policy) (cwd : FilePath) (backend : String)
    (objects : Array String) (job : Job) (result : IO.Process.Output) : IO Unit := do
  let musl := c.sysroot.toString ++ "/"
  ensure (!job.argv.any (·.startsWith musl) && job.orderedInputs.all (!·.path.toString.startsWith musl))
    s!"the freestanding link names an input of the musl sysroot {c.sysroot}"
  let mcwd := cwd / s!"musl-{backend}"
  IO.FS.createDirAll mcwd
  for name in objects do
    let (input, build) := if backend == "llvm" then (name ++ ".ll", c.compile) else (name ++ ".s", c.assemble)
    IO.FS.writeBinFile (mcwd / input) (← IO.FS.readBinFile (cwd / input))
    discard ((build mcwd (FilePath.mk input) (FilePath.mk (name ++ ".o"))).runChecked c)
    ensure ((← IO.FS.readBinFile (mcwd / (name ++ ".o"))) == (← IO.FS.readBinFile (cwd / (name ++ ".o"))))
      s!"the static-musl build's {name}.o differs from the freestanding build's"
  let image := FilePath.mk (backend ++ ".exe")
  let objectPaths := objects.map fun n => FilePath.mk (n ++ ".o")
  let link := c.link mcwd objectPaths image
  discard (link.runChecked c)
  withContext s!"audit static-musl link for {mcwd / image}" (auditLink c link image objectPaths)
  let other ← child (mcwd / image) #[] mcwd
  ensure (other.exitCode == result.exitCode && other.stdout == result.stdout &&
    other.stderr == result.stderr)
    s!"{cwd / image} and its static-musl build differ: exit {result.exitCode} vs {other.exitCode}, stdout {repr result.stdout} vs {repr other.stdout}, stderr {repr result.stderr} vs {repr other.stderr}"
  IO.println s!"ok   {cwd / image}: exit {result.exitCode}, stdout and stderr equal to its static-musl build"

/-- `golden`: the committed images of this system (`tests/golden/native_image/<system>`), which the
first directory's images must equal byte for byte. The opcode census and the ELF reader controls
read those images (ROADMAP R-0754); this check ties them to a native build on their own system. -/
private def smoke (p : Policy) (fixtures work : FilePath) (golden : Option FilePath)
    (comparison : Option Policy) : IO Unit := do
  let llvm := #["component", "launcher"]
  let lcb := #["lcb_body", "lcb_rt"]
  let mut baseline : Array (String × ByteArray) := #[]
  for fixture in ["answer", "trap"] do
    for dir in ["first", "second"] do
      let cwd := work / dir / fixture
      IO.FS.createDirAll cwd
      let inputs := (llvm.map (· ++ ".ll")) ++ (lcb.map (· ++ ".s")) ++ #["lcb_rt.ssa"]
      for input in inputs do
        IO.FS.writeBinFile (cwd / input) (← IO.FS.readBinFile (fixtures / dir / fixture / input))
      for name in llvm do
        discard ((p.compile cwd (FilePath.mk (name ++ ".ll")) (name ++ ".o")).runChecked p)
      for name in lcb do
        discard ((p.assemble cwd (FilePath.mk (name ++ ".s")) (name ++ ".o")).runChecked p)
      for (backend, objects) in [("llvm", llvm), ("lcb", lcb)] do
        let image := FilePath.mk (backend ++ ".exe")
        let objectPaths := objects.map fun n => FilePath.mk (n ++ ".o")
        let job := p.link cwd objectPaths image
        discard (job.runChecked p)
        withContext s!"audit native link for {cwd / image}" (auditLink p job image objectPaths)
        if fixture == "answer" && dir == "first" && backend == "llvm" then
          let reordered := p.link cwd objectPaths.reverse "reordered.exe"
          discard (reordered.runChecked p)
          let failure ← try
            auditLink p reordered "reordered.exe" objectPaths
            pure none
          catch e => pure (some e.toString)
          let format := if p.target == .armDarwin then "Mach-O" else "ELF"
          ensure (failure.any (· == s!"{format} linker consumed different ordered inputs"))
            s!"link audit accepted reordered {format} inputs"
        inspect p cwd (cwd / image)
        if p.target == .armDarwin && fixture == "answer" && dir == "first" && backend == "llvm" then
          let bytes ← IO.FS.readBinFile (cwd / image)
          -- The reserved header byte is outside the validated load command fields.
          let damaged := bytes.set! 28 (bytes[28]! ^^^ 1)
          let diagnostic ← try
            inspectMachO damaged
            pure none
          catch e => pure (some e.toString)
          ensure (diagnostic == some "Mach-O signature page hash mismatch: 0")
            "image inspection accepted an altered signed Mach-O page"
        let result ← child (cwd / image) #[] cwd
        let expected := if fixture == "answer" then 42 else 134
        let stderr := if fixture == "answer" then ""
          else "concrete: trap: overflow at tests/slice0/trap.con:4:14 (site 2)\n"
        ensure (result.exitCode == expected && result.stdout.isEmpty && result.stderr == stderr)
          s!"{cwd / image}: expected exit {expected}, received {result.exitCode}: {result.stdout}{result.stderr}"
        if let some g := golden then
          if dir == "first" then
            let committed := g / s!"{fixture}-{backend}.exe"
            ensure ((← IO.FS.readBinFile (cwd / image)) == (← IO.FS.readBinFile committed))
              s!"{cwd / image} differs from the committed {committed}"
        if let some c := comparison then
          if dir == "first" then
            compareWithMusl c cwd backend objects job result
      for name in inputs ++ ((llvm ++ lcb).map (· ++ ".o")) ++ #["llvm.exe", "lcb.exe"] do
        let key := fixture ++ "/" ++ name
        let bytes ← IO.FS.readBinFile (cwd / name)
        if dir == "first" then
          baseline := baseline.push (key, bytes)
        else
          ensure ((baseline.find? (fun (k, _) => k == key)).map Prod.snd == some bytes)
            s!"different build directories changed {key}"

/-- The path suffix of the executable the spawn audit records (`AuditSpawn.audit`'s
`root / ".lake/build/bin" / bin` for `packaged-concrete`). -/
private def auditedExecutableSuffix : String := "/.lake/build/bin/packaged-concrete"

/-- The digest the spawn audit recorded for the packaged executable. The whole record must parse
in the shared format (`Concrete.Artifact.Sha256.parseRecord`, the format
`ConcreteAudit.writeAuditRecord` writes), and exactly one entry names the audited executable. -/
private def recordedExecutableDigest (record : String) : Except String String := do
  let entries ← Concrete.Artifact.Sha256.parseRecord record
  let [(digest, _)] := entries.filter (·.2.endsWith auditedExecutableSuffix)
    | throw "spawn-audit record must name the packaged executable exactly once"
  return digest

/-- The installed executable must be byte-identical to the one the spawn audit recorded, after
Nix's fixup on this platform. -/
private def checkInstalledDigest (record : String) (installed : ByteArray) : Except String Unit := do
  let recorded ← recordedExecutableDigest record
  let some actual := hexDigest installed | throw "SHA-256 input too large"
  unless actual == recorded do throw "installed executable differs from the spawn-audit record"

/-- Check the installed CLI against the package build's spawn-audit record. The first control
changes one byte of the installed bytes and keeps the record, so only the digest comparison can
reject it; the record controls keep the installed bytes and alter only the record. -/
private def installedDigestControls (cli fixtures : FilePath) : IO Unit := do
  let record ← IO.FS.readFile (fixtures / "packaged-concrete.audit.sha256")
  let installed ← IO.FS.readBinFile cli
  IO.ofExcept (checkInstalledDigest record installed)
  ensure (installed.size > 0) s!"installed executable is empty: {cli}"
  let altered := installed.set! (installed.size / 2) (installed[installed.size / 2]! ^^^ 1)
  let diagnostic := match checkInstalledDigest record altered with
    | .ok () => none
    | .error e => some e
  ensure (diagnostic == some "installed executable differs from the spawn-audit record")
    "installed digest check accepted an altered executable"
  -- Record controls on the real record with the real executable: dropping or duplicating the
  -- executable's entry, or the final line feed, must each be rejected for that reason alone.
  let lines := (record.splitOn "\n").dropLast
  let (exeLines, others) := lines.partition (·.endsWith auditedExecutableSuffix)
  let joined (ls : List String) := String.join (ls.map (· ++ "\n"))
  let recordRejects (context altered diagnostic : String) : IO Unit :=
    ensure (match checkInstalledDigest altered installed with
        | .ok () => false
        | .error e => e == diagnostic)
      s!"installed digest check: {context} was not rejected with '{diagnostic}'"
  let once := "spawn-audit record must name the packaged executable exactly once"
  recordRejects "a record without the executable's entry" (joined others) once
  recordRejects "a record naming the executable twice" (joined (lines ++ exeLines)) once
  recordRejects "a record without its final line feed" (String.ofList record.toList.dropLast)
    "digest record does not end with a line feed"

private def qualify (attrsPath out : String) : IO Unit := do
  let attrs ← IO.ofExcept (Json.parse (← IO.FS.readFile attrsPath))
  let path (key : String) : IO FilePath := return FilePath.mk (← IO.ofExcept (field attrs key))
  let work ← IO.currentDir
  let package ← path "package"
  let policyPath := package / "share/concrete/tool-policy.json"
  let raw ← IO.FS.readFile policyPath
  let target ← IO.ofExcept (Target.decode (← IO.ofExcept (field attrs "systemName")))
  let p ← withContext s!"decode {target.name} policy {policyPath}" (IO.ofExcept (decode target raw))
  withContext s!"check schema controls for {policyPath}" (schemaControls target raw)
  let cli := package / "bin/concrete"
  withContext s!"compare {cli} with the spawn-audit record"
    (installedDigestControls cli (← path "fixtures"))
  discard (checkedChild cli #["check-native-policy"] work #[])
  withContext s!"qualify the dependency graph of {policyPath}" (graphCheck p attrs)
  dispatchControls p work
  installedControls p cli ((← path "fixtures") / "publication-control/bin/concrete-publication-control")
    (work / "installation") (← path "redirfd") (← path "ln") raw work
  if target != .armDarwin then
    let diagnostic ← try
      inspect p work (← IO.appPath)
      pure none
    catch e => pure (some e.toString)
    ensure (diagnostic == some "static ELF contains INTERP") "image inspection accepted a dynamic ELF"
  let golden ← if target == .armDarwin then pure none else some <$> path "goldenImages"
  -- The freestanding profile is compared with the static-musl build of the same objects.
  let comparison ← match p.platform with
    | .armLinuxFreestanding _ => do
      let file ← path "comparisonPolicy"
      let c ← withContext s!"decode comparison policy {file}" (IO.ofExcept (decode target (← IO.FS.readFile file)))
      let .armLinux _ := c.platform
        | throw (IO.userError s!"comparison policy {file} is not the static-musl profile")
      ensure (c.clang == p.clang && c.linker == p.linker) "comparison policy names other tools"
      verifyFiles c
      pure (some c)
    | _ => pure none
  smoke p (← path "fixtures") work golden comparison
  IO.FS.writeFile out s!"{target.name}: installed policy, substitution controls, and two-directory native builds passed{if golden.isSome then ", equal to the committed images" else ""}{if comparison.isSome then ", observed equal to their static-musl builds" else ""}\n"

def main (args : List String) : IO Unit := do
  let [attrsPath, out] := args | throw (IO.userError "usage: qualify-policy NIX_ATTRIBUTES OUTPUT")
  withContext s!"qualify native policy from Nix attributes {attrsPath}, report {out}" (qualify attrsPath out)
