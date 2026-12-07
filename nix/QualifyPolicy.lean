import PolicyGraph

open Lean System Concrete NativePolicy

private def ensure (ok : Bool) (message : String) : IO Unit :=
  unless ok do throw (IO.userError message)

private def has (s part : String) : Bool := (s.splitOn part).length > 1

private def child (cmd : FilePath) (args : Array String) (cwd : FilePath)
    (env : Array (String × String) := environment) : IO IO.Process.Output :=
  IO.Process.output {
    cmd := cmd.toString
    args
    cwd := some cwd
    inheritEnv := false
    env := env.map fun (k, v) => (k, some v)
  }

private def success (output : IO.Process.Output) : IO String := do
  ensure (output.exitCode == 0) s!"process exited {output.exitCode}: {output.stdout}{output.stderr}"
  return output.stdout

private def rejected (output : IO.Process.Output) (diagnostic : String) : IO Unit :=
  ensure (output.exitCode != 0 && has output.stderr diagnostic)
    s!"expected rejection '{diagnostic}', received {output.exitCode}: {output.stderr}"

private def graphCheck (p : Policy) (attrs : Json) : IO Unit := do
  let native ← IO.ofExcept (PolicyGraph.read attrs "nativeClosure")
  let installed ← IO.ofExcept (PolicyGraph.read attrs "packageClosure")
  ensure (p.closure.toList == native.toList) "policy differs from the native Nix graph"
  for (path, digest) in native.toList do
    ensure (installed.get? path == some digest) s!"installed package is missing native output: {path}"
  let libs ← PolicyGraph.libraries native
  ensure (p.runtimeLibraries.map (·.path) == libs) "policy omits a native shared library"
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
    ensure (sdk.stubs.map (·.path) == (← PolicyGraph.sdkStubs p.sysroot)) "policy omits an SDK stub"
  | .x86Linux m | .armLinux m =>
    ensure (m.readelf.identity.path == llvm / "bin/llvm-readelf" && m.readelf.revision == revision)
      "incorrect ELF inspector"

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
  refuse (.obj (obj.insert "platform" (.obj (platform.erase
    (if target == .armDarwin then "libSystem" else "crt1"))))) "expected fields"
  let tool ← IO.ofExcept (field (α := Json) parsed "clang" >>= Json.getObj?)
  let file ← IO.ofExcept (parsed.getObjVal? "clang" >>= (·.getObjVal? "file") >>= Json.getObj?)
  refuse (.obj (obj.insert "clang" (.obj (tool.insert "file"
    (.obj (file.insert "sha256" (.str "invalid"))))))) "invalid file SHA-256"
  refuse (.obj (obj.insert "storeClosure" (Json.mkObj []))) "outside native policy closure"
  refuse (.obj (obj.insert "sysroot" (.str "/nix/store/invalid"))) "noncanonical Nix store path"
  let libraries : Array Json ← IO.ofExcept (field parsed "runtimeLibraries")
  refuse (.obj (obj.insert "runtimeLibraries" (.arr #[]))) "empty runtime library list"
  refuse (.obj (obj.insert "runtimeLibraries" (.arr (libraries ++ libraries))))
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

private def installedControls (p : Policy) (cli copy : FilePath) (raw : String) (work : FilePath) :
    IO Unit := do
  let startup := work / "startup"
  IO.FS.writeFile startup "echo unexpected-shell-startup >&2\n"
  let poison := environment ++ #[("BASH_ENV", startup.toString), ("ENV", startup.toString),
    ("CONCRETE_SLICE0_CLANG", "/invalid-clang"), ("CONCRETE_SLICE0_REFERENCE_CLANG", "/invalid-clang"),
    ("PATH", "/invalid-path"), ("HOME", "/invalid-home")]
  for args in [#["help"], #["facts"], #["check-native-policy"]] do
    let result ← child cli args work poison
    discard (success result)
    ensure (result.stderr.isEmpty) s!"unexpected CLI diagnostic: {result.stderr}"
  for name in ["LD_PRELOAD", "DYLD_INSERT_LIBRARIES"] do
    -- A dynamic ELF loader diagnoses this absent input before it enters Lean.
    let value := if p.target == .armDarwin then "" else "/absent-preload-control"
    let result ← child cli #["--version"] work (poison.push (name, value))
    if p.target == .armDarwin then
      rejected result s!"loader override is present: {name}"
    else
      discard (success result)
      ensure result.stderr.isEmpty s!"installed Linux executable consulted {name}: {result.stderr}"
  match p.platform with
  | .x86Linux m | .armLinux m =>
    let headers ← success (← child m.readelf.identity.path #["-l", "-d", "-W", cli.toString] work)
    for bad in ["INTERP", "(NEEDED)", "(RPATH)", "(RUNPATH)"] do
      ensure (!has headers bad) s!"installed Linux executable contains {bad}"
  | .armDarwin _ => pure ()
  let version ← success (← child cli #["--version"] work poison)
  ensure (version == "0.1.0\n") "incorrect installed Concrete version"
  let build ← child cli #["build", "answer.con", "-o", "out"] work poison
  rejected build "native build is unavailable until the 7d.2 Lean runner lands"
  ensure (!has build.stderr "unexpected-shell-startup" && !(← (work / "out").pathExists))
    "the installed build entered a helper or created an output"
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
  rejected (← child copiedCli #["check-native-policy"] work poison) "native tool policy digest mismatch"
  IO.FS.writeFile policyFile raw
  discard (success (← child copiedCli #["check-native-policy"] work poison))

private def word (bytes : ByteArray) (offset : Nat) (bigEndian := false) : Nat :=
  (List.range 4).foldl (fun n i =>
    n * 256 + bytes[offset + (if bigEndian then i else 3 - i)]!.toNat) 0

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
    let some digest := Artifact.Sha256.hash (image.extract offset (min start (offset + pageBytes)))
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
        header (offset + 12) == 0x000f0000 && header (offset + 16) == 0x000f0000)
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
  let headers ← success (← (p.inspect cwd image).run)
  match p.platform with
  | .x86Linux _ | .armLinux _ =>
    for bad in ["INTERP", "DYNAMIC", ".interp", ".dynamic", ".note.gnu.build-id"] do
      ensure (!has headers bad) s!"static ELF contains {bad}"
  | .armDarwin _ =>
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

private def auditLink (p : Policy) (job : Job) (image : FilePath) : IO Unit := do
  let dep := image.toString ++ ".deps"
  let inspectArgv := match p.platform with
    | .x86Linux _ | .armLinux _ => #["--dependency-file=" ++ dep]
    | .armDarwin _ => #["-dependency_info", dep]
  let original ← IO.FS.readBinFile (job.cwd / image)
  discard (success (← ({ job with argv := job.argv ++ inspectArgv }).run))
  ensure ((← IO.FS.readBinFile (job.cwd / image)) == original) "dependency auditing changed the image"
  let expected := job.orderedInputs.map Input.path
  match p.platform with
  | .x86Linux _ | .armLinux _ =>
    let raw ← IO.FS.readFile (job.cwd / dep)
    let rule := (raw.splitOn "\n\n").head!
    let paths := (rule.splitOn "\n").tail.map fun line =>
      FilePath.mk ((line.replace "\\" "").trimAscii.toString)
    ensure (paths.toArray == expected) "ELF linker consumed different ordered inputs"
  | .armDarwin sdk =>
    let paths ← machoDependencies (← IO.FS.readBinFile (job.cwd / dep))
    let resolve (path : FilePath) := IO.FS.realPath (job.cwd / path)
    let required ← expected.mapM resolve
    let actual ← paths.mapM fun path => resolve (FilePath.mk path)
    let allowed := required ++ sdk.stubs.map (·.resolved)
    for path in actual do
      ensure (allowed.contains path) s!"Mach-O linker consumed an unpinned input: {path}"
    for path in required do
      ensure (actual.contains path) s!"Mach-O linker omitted an ordered input: {path}"

private def smoke (p : Policy) (fixtures work : FilePath) : IO Unit := do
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
        discard (success (← (p.compile cwd (FilePath.mk (name ++ ".ll")) (name ++ ".o")).run))
      for name in lcb do
        discard (success (← (p.assemble cwd (FilePath.mk (name ++ ".s")) (name ++ ".o")).run))
      for (backend, objects) in [("llvm", llvm), ("lcb", lcb)] do
        let image := FilePath.mk (backend ++ ".exe")
        let job := p.link cwd (objects.map fun n => FilePath.mk (n ++ ".o")) image
        discard (success (← job.run))
        auditLink p job image
        inspect p cwd (cwd / image)
        let result ← child (cwd / image) #[] cwd
        let expected := if fixture == "answer" then 42 else 134
        let stderr := if fixture == "answer" then ""
          else "concrete: trap: overflow at tests/slice0/trap.con:4:14 (site 2)\n"
        ensure (result.exitCode == expected && result.stdout.isEmpty && result.stderr == stderr)
          s!"{backend}/{fixture}: unexpected exit {result.exitCode}: {result.stdout}{result.stderr}"
      for name in inputs ++ ((llvm ++ lcb).map (· ++ ".o")) ++ #["llvm.exe", "lcb.exe"] do
        let key := fixture ++ "/" ++ name
        let bytes ← IO.FS.readBinFile (cwd / name)
        if dir == "first" then
          baseline := baseline.push (key, bytes)
        else
          ensure ((baseline.find? (fun (k, _) => k == key)).map Prod.snd == some bytes)
            s!"different build directories changed {key}"

def main (args : List String) : IO Unit := do
  let [attrsPath, out] := args | throw (IO.userError "expected Nix attributes and output")
  let attrs ← IO.ofExcept (Json.parse (← IO.FS.readFile attrsPath))
  let path (key : String) : IO FilePath := return FilePath.mk (← IO.ofExcept (field attrs key))
  let work ← IO.currentDir
  let package ← path "package"
  let raw ← IO.FS.readFile (package / "share/concrete/tool-policy.json")
  let target ← IO.ofExcept (Target.decode (← IO.ofExcept (field attrs "systemName")))
  let p ← IO.ofExcept (decode target raw)
  graphCheck p attrs
  schemaControls target raw
  installedControls p (package / "bin/concrete") (work / "installation") raw work
  smoke p (← path "fixtures") work
  IO.FS.writeFile out s!"{target.name}: installed policy, substitution controls, and two-directory native builds passed\n"
