import NativePolicy

/-!
# From-source toolchain qualification (ROADMAP R-0761)

A host tool, run outside any Nix build because it drives the Nix daemon. Each run's results are
test evidence, not proofs.

`record` (run on one host, from a clean checkout of the exact commit):
1. Evaluates `packages.<system>.toolchain-from-source` (nix/toolchain-from-source.nix) at that commit
   and reads its whole derivation closure, which is the toolchain: no list of tools is written here.
2. Realises every derivation of the closure, then rebuilds every derivation that is not fixed-output
   with `nix-store --realise --check`: the daemon builds it again in its sandbox from its inputs and
   compares the new output with the stored one, which came from the binary cache or an earlier local
   build. Each output's NAR hash is recorded with the check's result. Every derivation equal to its
   rebuild, inductively from the seed, means the closure equals what a build with no binary
   substituter would produce on this host. Fixed-output derivations (sources, pinned by hash) are not
   rebuilt.
3. Names the bootstrap seed: the outputs of fixed-output derivations that some derivation of the
   closure runs as its builder, with every fixed-output input of that derivation.
4. Compares the `concrete` package, its fixtures and the policy check built with Lean from source
   with those built with the release archive's Lean (`packages.<system>.concrete`,
   `checks.<system>.native-tool-policy`) file by file, and builds every slice-0 corpus program with
   both installed CLIs and compares their results with each other and with the committed images.
5. Writes the record: format and version, the repository commit, the host, the times, the seed,
   every derivation, every comparison, and the findings and incomplete observations derived from
   them. A difference is a finding; nothing is normalised away.

`compare A B` compares two hosts' records of the same commit and system: every output's NAR hash,
the seed and every artifact digest. `control` runs the planted-nondeterminism control through the
same rebuild check, and the record decoder and comparison controls on a real record.
-/

open Lean System Concrete.NativePolicy

namespace Concrete.QualifyToolchain

/-- The record format this tool writes and the only one it reads (fail closed on any other). -/
def recordFormat : String := "concrete-toolchain-record"
def recordVersion : Nat := 1

/-! ## Processes -/

private def run (cmd : String) (args : Array String) (cwd : Option FilePath := none) :
    IO IO.Process.Output :=
  withContext s!"run {commandContext cmd args cwd}" (IO.Process.output { cmd, args, cwd })

private def stdoutOf (cmd : String) (args : Array String) (cwd : Option FilePath := none) : IO String := do
  checkedOutput (commandContext cmd args cwd) (← run cmd args cwd)

private def trimmed (s : String) : String := s.trimAscii.toString

/-- A long build whose progress the operator watches: the streams are inherited. -/
private def streamed (cmd : String) (args : Array String) : IO UInt32 := do
  let child ← IO.Process.spawn { cmd, args, stdin := .null }
  child.wait

private def lastLines (n : Nat) (s : String) : String :=
  let lines := s.splitOn "\n"
  "\n".intercalate (lines.drop (lines.length - n))

private def has (s part : String) : Bool := (s.splitOn part).length > 1

private def ensure (ok : Bool) (message : String) : IO Unit :=
  unless ok do throw (IO.userError message)

/-! ## Derivation closure -/

structure Derivation where
  drv : String
  builder : String
  fixed : Bool
  inputs : Array String
  outputs : Array String
  deriving Inhabited

private def storePath (name : String) : String :=
  if name.startsWith "/nix/store/" then name else "/nix/store/" ++ name

/-- `nix derivation show --recursive` in its version-4 format; any other format is refused. -/
private def parseClosure (raw : String) : Except String (Array Derivation) := do
  let j ← Json.parse raw
  fields j ["derivations", "version"]
  let version : Nat ← field j "version"
  require (version == 4) s!"unsupported `nix derivation show` format version {version}"
  let drvs ← (← j.getObjVal? "derivations").getObj?
  let mut result := #[]
  for (name, d) in drvs.toList do
    let builder : String ← field d "builder"
    let outs ← (← d.getObjVal? "outputs").getObj?
    require (!outs.toList.isEmpty) s!"{name}: no outputs"
    let fixed := outs.toList.all fun (_, o) => (o.getObjVal? "hash").toOption.isSome
    let paths := outs.toList.filterMap fun (_, o) =>
      ((o.getObjValAs? String "path").toOption).map storePath
    let inputs ← ((← d.getObjVal? "inputs").getObjVal? "drvs") >>= Json.getObj?
    result := result.push {
      drv := storePath name, builder, fixed
      inputs := (inputs.toList.map fun (n, _) => storePath n).toArray
      outputs := if paths.length == outs.toList.length then paths.toArray else #[] }
  return result.qsort (·.drv < ·.drv)

/-- Fill the output paths the derivation listing omits (fixed-output derivations). -/
private def withOutputs (d : Derivation) : IO Derivation := do
  if !d.outputs.isEmpty then return d
  let out ← stdoutOf "nix-store" #["--query", "--outputs", d.drv]
  let paths := ((out.splitOn "\n").map trimmed).filter (!·.isEmpty)
  ensure (!paths.isEmpty) s!"no outputs for {d.drv}"
  return { d with outputs := paths.toArray }

private def closure (drv : String) : IO (Array Derivation) := do
  let raw ← stdoutOf "nix" #["derivation", "show", "--recursive", drv]
  let ds ← IO.ofExcept ((parseClosure raw).mapError (s!"derivation closure of {drv}: " ++ ·))
  ds.mapM withOutputs

/-! ## Store facts -/

structure PathInfo where
  narHash : String
  signers : Array String
  builtLocally : Bool
  deriving Inhabited, BEq

private def invalidPaths (paths : Array String) : IO (Std.HashSet String) := do
  if paths.isEmpty then return {}
  let out ← stdoutOf "nix-store" (#["--check-validity", "--print-invalid"] ++ paths)
  return Std.HashSet.ofList (((out.splitOn "\n").map trimmed).filter (!·.isEmpty))

private def pathInfos (paths : Array String) : IO (Std.HashMap String PathInfo) := do
  if paths.isEmpty then return {}
  let raw ← stdoutOf "nix" (#["path-info", "--json"] ++ paths)
  let j ← IO.ofExcept (Json.parse raw)
  let obj ← IO.ofExcept j.getObj?
  let mut result := {}
  for (path, info) in obj.toList do
    let narHash : String ← IO.ofExcept (field info "narHash")
    let sigs : Array String ← IO.ofExcept (field info "signatures")
    let ultimate : Bool ← IO.ofExcept (field info "ultimate")
    result := result.insert path ⟨narHash, sigs.map (·.splitOn ":" |>.head!), ultimate⟩
  for p in paths do
    ensure (result.contains p) s!"nix path-info did not describe {p}"
  return result

private def narHashOf (path : String) : IO String :=
  return trimmed (← stdoutOf "nix" #["hash", "path", "--type", "sha256", path])

/-! ## The rebuild check -/

inductive Check where
  | identical
  /-- The rebuild's NAR hash of each differing output. -/
  | different (rebuilt : Array (String × String))
  | failed (log : String)
  | notRun
  deriving Inhabited, BEq

def Check.label : Check → String
  | .identical => "identical"
  | .different _ => "different"
  | .failed _ => "failed"
  | .notRun => "not-run"

/-- A build log as text: UTF-8 when it is, otherwise each byte as the character of that code point,
so that a log with other bytes is still recorded rather than ending the run. -/
private def logText (bytes : ByteArray) : String :=
  (String.fromUTF8? bytes).getD (String.ofList (bytes.toList.map fun b => Char.ofNat b.toNat))

/-- The exit status and standard error of a check; its standard output is discarded. -/
private def runCheck (args : Array String) : IO (UInt32 × String) := do
  let child ← IO.Process.spawn {
    cmd := "nix-store", args, stdin := .null, stdout := .null, stderr := .piped }
  let err ← child.stderr.readBinToEnd
  return (← child.wait, logText err)

/-- Rebuild one derivation whose outputs are valid and compare: the one check `record` and the
planted control share. An error starting or reading the rebuild is a failed check of that
derivation, which leaves the record incomplete. -/
def checkDerivation (d : Derivation) (cores : Nat) : IO Check := do
  try
    let (status, stderr) ← runCheck #["--realise", "--check", "--keep-failed", "--cores",
      toString cores, d.drv]
    if status == 0 then return .identical
    -- Nix keeps a differing rebuild beside the stored output as `<output>.check`.
    if has stderr "may not be deterministic" then
      let mut rebuilt := #[]
      for p in d.outputs do
        if ← (FilePath.mk (p ++ ".check")).pathExists then
          rebuilt := rebuilt.push (p, ← narHashOf (p ++ ".check"))
      unless rebuilt.isEmpty do return .different rebuilt
    return .failed (lastLines 20 stderr)
  catch e => return .failed s!"check could not run: {e}"

private def checkToJson (drv : String) : Check → Json
  | .identical => Json.mkObj [("drv", toJson drv), ("check", toJson "identical")]
  | .different r => Json.mkObj [("drv", toJson drv), ("check", toJson "different"),
      ("rebuilt", Json.mkObj (r.toList.map fun (p, h) => (p, toJson h)))]
  | .failed log => Json.mkObj [("drv", toJson drv), ("check", toJson "failed"), ("log", toJson log)]
  | .notRun => Json.mkObj [("drv", toJson drv), ("check", toJson "not-run")]

private def checkOfJson (j : Json) : Except String (String × Check) := do
  let drv : String ← field j "drv"
  let label : String ← field j "check"
  match label with
  | "identical" => fields j ["drv", "check"]; return (drv, .identical)
  | "not-run" => fields j ["drv", "check"]; return (drv, .notRun)
  | "failed" => fields j ["drv", "check", "log"]; return (drv, .failed (← field j "log"))
  | "different" =>
    fields j ["drv", "check", "rebuilt"]
    let r ← (← j.getObjVal? "rebuilt").getObj?
    let pairs ← r.toList.mapM fun (p, h) => do return (p, ← h.getStr?)
    require (!pairs.isEmpty) s!"{drv}: a different check names no output"
    return (drv, .different pairs.toArray)
  | other => throw s!"{drv}: unknown check result {other}"

/-! ## Journal: resumable checks across invocations -/

/-- Two results for one derivation: an observed difference outranks an identical rebuild, and any
observation outranks a failure, so a retried failure counts and a difference is never forgotten. -/
private def strongest : Option Check → Check → Check
  | some (.different r), _ => .different r
  | _, .different r => .different r
  | some .identical, _ => .identical
  | _, c => c

/-- Checked derivations from earlier invocations on this host. A derivation path determines its
build, so a result stays valid for every toolchain whose closure contains it. A final line without
its line feed (an interrupted write) is dropped and that derivation is checked again; any other
malformed line is refused. -/
private def readJournal (dir : FilePath) : IO (Std.HashMap String Check) := do
  IO.FS.createDirAll dir
  let mut done : Std.HashMap String Check := {}
  for entry in ← dir.readDir do
    unless entry.fileName.endsWith ".jsonl" do continue
    let text ← IO.FS.readFile entry.path
    let lines := text.splitOn "\n"
    -- `lines.getLast!` is the text after the final line feed: empty unless the write was cut.
    for line in lines.dropLast do
      let (drv, check) ← IO.ofExcept ((Json.parse line >>= checkOfJson).mapError
        (s!"journal {entry.path}: " ++ ·))
      done := done.insert drv (strongest (done.get? drv) check)
  return done

private def worker (journal : FilePath) (index : Nat) (todo : Array Derivation) (cores : Nat)
    (total : Nat) (counter : IO.Ref Nat) : IO (Array (String × Check)) := do
  let handle ← IO.FS.Handle.mk (journal / s!"worker-{index}.jsonl") .append
  let mut results := #[]
  for d in todo do
    let c ← checkDerivation d cores
    handle.putStrLn (checkToJson d.drv c).compress
    handle.flush
    let n ← counter.modifyGet fun n => (n + 1, n + 1)
    IO.eprintln s!"[{n}/{total}] {c.label} {d.drv}"
    results := results.push (d.drv, c)
  return results

/-! ## Artifacts -/

private def digest (path : FilePath) : IO String := do
  let (_, some d) ← readWithDigest path false | throw (IO.userError s!"cannot digest {path}")
  return d

/-- Every entry of a store output or a build directory, by relative name: a file's SHA-256, or the
kind of any other entry, so that a type change is a difference too. -/
private partial def treeDigests (root : FilePath) (rel : String := "") :
    IO (Array (String × String)) := do
  let here := if rel.isEmpty then root else root / rel
  let m ← here.symlinkMetadata
  match m.type with
  | .file => return #[(rel, ← digest here)]
  | .dir =>
    let entries := (← here.readDir).map (·.fileName) |>.qsort (· < ·)
    let mut out := #[]
    for e in entries do
      out := out ++ (← treeDigests root (if rel.isEmpty then e else rel ++ "/" ++ e))
    return out
  | .symlink => return #[(rel, s!"symlink to {← IO.FS.realPath here}")]
  | _ => return #[(rel, "special file")]

structure Artifact where
  name : String
  cached : Option String
  fromSource : Option String
  deriving Inhabited, BEq

/-- The entries of two trees by name. A tree that is missing on both sides (an output that failed to
build on both) is one artifact absent on both sides, which is a finding. -/
private def pairTrees (label : String) (cached fromSource : Array (String × String)) : Array Artifact :=
  if cached.isEmpty && fromSource.isEmpty then #[{ name := label, cached := none, fromSource := none }] else
  let names := (cached.map (·.1) ++ fromSource.map (·.1)).toList.eraseDups.toArray.qsort (· < ·)
  names.map fun n =>
    let look (t : Array (String × String)) := (t.find? (·.1 == n)).map (·.2)
    { name := if n.isEmpty then label else label ++ "/" ++ n
      cached := look cached
      fromSource := look fromSource }

/-- A committed image compared with the image each CLI built. -/
structure Golden where
  image : String
  golden : String
  cached : Option String
  fromSource : Option String
  deriving Inhabited, BEq

/-! ## Record -/

structure Host where
  uname : String
  cpu : String
  nix : String
  /-- SHA-256 of `/etc/machine-id`: tells hosts apart without publishing the identifier. -/
  machine : String
  deriving Inhabited, BEq

structure Entry where
  drv : String
  fixed : Bool
  outputs : Array (String × PathInfo)
  check : Check
  deriving Inhabited, BEq

structure SeedPath where
  drv : String
  path : String
  narHash : String
  deriving Inhabited, BEq

structure Record where
  repo : String
  system : String
  host : Host
  started : String
  finished : String
  toolchain : String
  seed : Array SeedPath
  derivations : Array Entry
  artifacts : Array Artifact
  goldens : Array Golden
  deriving Inhabited

private def absent : Option String → String
  | some d => d
  | none => "absent"

/-- The differences a record shows. Derived from its contents, never stored independently. -/
def Record.findings (r : Record) : Array String := Id.run do
  let mut out := #[]
  for e in r.derivations do
    if let .different rebuilt := e.check then
      for (path, h) in rebuilt do
        let stored := ((e.outputs.find? (·.1 == path)).map (·.2.narHash)).getD "unknown"
        out := out.push s!"rebuild differs from the stored output: {path} ({e.drv}): stored {stored}, rebuilt {h}"
  for a in r.artifacts do
    unless a.cached == a.fromSource && a.cached.isSome do
      out := out.push s!"cached-toolchain and from-source builds differ: {a.name}: {absent a.cached} vs {absent a.fromSource}"
  for g in r.goldens do
    for (side, d) in [("cached-toolchain", g.cached), ("from-source", g.fromSource)] do
      unless d == some g.golden do
        out := out.push s!"{side} image differs from the committed image: {g.image}: {absent d} vs {g.golden}"
  return out

/-- Observations a record lacks: a rebuild that failed or never ran, an output that is not valid. -/
def Record.incomplete (r : Record) : Array String := Id.run do
  let mut out := #[]
  for e in r.derivations do
    match e.check with
    | .failed log => out := out.push s!"rebuild failed: {e.drv}: {log}"
    | .notRun => unless e.fixed do out := out.push s!"rebuild not run: {e.drv}"
    | _ => pure ()
    if e.outputs.isEmpty then out := out.push s!"outputs not valid: {e.drv}"
  return out

private def infoJson (i : PathInfo) : Json :=
  Json.mkObj [("narHash", toJson i.narHash), ("signers", toJson i.signers),
    ("builtLocally", toJson i.builtLocally)]

private def optJson : Option String → Json
  | some s => toJson s
  | none => Json.null

def Record.encode (r : Record) : Json :=
  Json.mkObj [
    ("format", toJson recordFormat), ("version", toJson recordVersion), ("repo", toJson r.repo),
    ("system", toJson r.system),
    ("host", Json.mkObj [("uname", toJson r.host.uname), ("cpu", toJson r.host.cpu),
      ("nix", toJson r.host.nix), ("machine", toJson r.host.machine)]),
    ("started", toJson r.started), ("finished", toJson r.finished), ("toolchain", toJson r.toolchain),
    ("seed", Json.arr (r.seed.map fun s =>
      Json.mkObj [("drv", toJson s.drv), ("path", toJson s.path), ("narHash", toJson s.narHash)])),
    ("derivations", Json.arr (r.derivations.map fun e =>
      Json.mkObj [("drv", toJson e.drv), ("fixedOutput", toJson e.fixed),
        ("outputs", Json.mkObj (e.outputs.toList.map fun (p, i) => (p, infoJson i))),
        ("check", checkToJson e.drv e.check)])),
    ("artifacts", Json.arr (r.artifacts.map fun a =>
      Json.mkObj [("name", toJson a.name), ("cached", optJson a.cached),
        ("fromSource", optJson a.fromSource)])),
    ("goldens", Json.arr (r.goldens.map fun g =>
      Json.mkObj [("image", toJson g.image), ("golden", toJson g.golden), ("cached", optJson g.cached),
        ("fromSource", optJson g.fromSource)])),
    ("findings", toJson r.findings), ("incomplete", toJson r.incomplete)]

private def optField (j : Json) (key : String) : Except String (Option String) := do
  match ← j.getObjVal? key with
  | .null => return none
  | v => return some (← v.getStr?)

private def unique (names : Array String) (what : String) : Except String Unit :=
  require (names.toList.eraseDups.length == names.size) s!"duplicate {what}"

/-- Strict decoding: the exact fields, this format and version, no duplicates, and stored findings
and incomplete observations equal to the ones the contents imply. -/
def Record.decode (j : Json) : Except String Record := do
  fields j ["format", "version", "repo", "system", "host", "started", "finished", "toolchain", "seed",
    "derivations", "artifacts", "goldens", "findings", "incomplete"]
  let format : String ← field j "format"
  require (format == recordFormat) s!"not a toolchain record: format {format}"
  let version : Nat ← field j "version"
  require (version == recordVersion) s!"unsupported toolchain record version {version}"
  let repo : String ← field j "repo"
  require (repo.length == 40 && repo.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f'))
    s!"repo is not a full commit SHA: {repo}"
  let h ← j.getObjVal? "host"
  fields h ["uname", "cpu", "nix", "machine"]
  let host : Host := ⟨(← field h "uname"), (← field h "cpu"), (← field h "nix"), (← field h "machine")⟩
  let seed ← (← field (α := Array Json) j "seed").mapM fun s => do
    fields s ["drv", "path", "narHash"]
    return ({ drv := (← field s "drv"), path := (← field s "path"), narHash := (← field s "narHash") } : SeedPath)
  let derivations ← (← field (α := Array Json) j "derivations").mapM fun e => do
    fields e ["drv", "fixedOutput", "outputs", "check"]
    let drv : String ← field e "drv"
    let outs ← (← e.getObjVal? "outputs").getObj?
    let outputs ← outs.toList.toArray.mapM fun (p, i) => do
      fields i ["narHash", "signers", "builtLocally"]
      return (p, ({
        narHash := (← field i "narHash"), signers := (← field i "signers")
        builtLocally := (← field i "builtLocally") } : PathInfo))
    let (checked, check) ← checkOfJson (← e.getObjVal? "check")
    require (checked == drv) s!"{drv}: check names {checked}"
    return ({ drv, fixed := (← field e "fixedOutput"), outputs, check } : Entry)
  unique (derivations.map (·.drv)) "derivation"
  let artifacts ← (← field (α := Array Json) j "artifacts").mapM fun a => do
    fields a ["name", "cached", "fromSource"]
    return ({
      name := (← field a "name"), cached := (← optField a "cached")
      fromSource := (← optField a "fromSource") } : Artifact)
  unique (artifacts.map (·.name)) "artifact"
  let goldens ← (← field (α := Array Json) j "goldens").mapM fun g => do
    fields g ["image", "golden", "cached", "fromSource"]
    return ({
      image := (← field g "image"), golden := (← field g "golden")
      cached := (← optField g "cached"), fromSource := (← optField g "fromSource") } : Golden)
  unique (goldens.map (·.image)) "golden image"
  let r : Record := {
    repo, system := (← field j "system"), host, started := (← field j "started")
    finished := (← field j "finished"), toolchain := (← field j "toolchain")
    seed, derivations, artifacts, goldens }
  let findings : Array String ← field j "findings"
  let incomplete : Array String ← field j "incomplete"
  require (findings == r.findings) "stored findings differ from the ones the record's contents imply"
  require (incomplete == r.incomplete)
    "stored incomplete observations differ from the ones the record's contents imply"
  return r

def Record.read (path : FilePath) : IO Record := do
  withContext s!"read toolchain record {path}" do
    IO.ofExcept (Json.parse (← IO.FS.readFile path) >>= Record.decode)

/-! ## Comparing two hosts -/

/-- Every difference between two hosts' records, after refusing records that are not comparable:
another commit, system or toolchain derivation, or the same host twice. -/
def compare (a b : Record) : Except String (Array String) := do
  require (a.repo == b.repo) s!"records of different commits: {a.repo} and {b.repo}"
  require (a.system == b.system) s!"records of different systems: {a.system} and {b.system}"
  require (a.toolchain == b.toolchain) "records of different toolchain derivations"
  require (a.host.machine != b.host.machine) "both records come from the same host"
  let mut out := #[]
  for (label, r) in [("first host", a), ("second host", b)] do
    out := out ++ (r.findings ++ r.incomplete).map (s!"{label}: " ++ ·)
  let outputsOf (r : Record) : Std.HashMap String String := r.derivations.foldl (init := {})
    fun m e => e.outputs.foldl (init := m) fun m (p, i) => m.insert p i.narHash
  let oa := outputsOf a
  let ob := outputsOf b
  let paths := (oa.toList.map (·.1) ++ ob.toList.map (·.1)).eraseDups.toArray.qsort (· < ·)
  for p in paths do
    unless oa.get? p == ob.get? p do
      out := out.push s!"NAR hash differs across hosts: {p}: {absent (oa.get? p)} vs {absent (ob.get? p)}"
  unless a.seed == b.seed do out := out.push "the hosts name different bootstrap seeds"
  let names := (a.artifacts.map (·.name) ++ b.artifacts.map (·.name)).toList.eraseDups.toArray.qsort (· < ·)
  for n in names do
    let x := a.artifacts.find? (·.name == n)
    let y := b.artifacts.find? (·.name == n)
    for (side, f) in [("cached-toolchain", Artifact.cached), ("from-source", Artifact.fromSource)] do
      let dx := x.bind f
      let dy := y.bind f
      unless dx == dy do
        out := out.push s!"{side} artifact differs across hosts: {n}: {absent dx} vs {absent dy}"
  return out

/-! ## Recording on this host -/

/-- The flake at the checked-out commit, which must have no uncommitted changes to tracked files. -/
private def pinnedFlake : IO (String × String) := do
  let repoDir ← IO.currentDir
  let sha := trimmed (← stdoutOf "git" #["rev-parse", "HEAD"])
  let dirty ← stdoutOf "git" #["status", "--porcelain", "--untracked-files=no"]
  ensure dirty.isEmpty s!"the checkout has uncommitted changes to tracked files; record a clean commit:\n{dirty}"
  -- Nix reads a shallow clone (CI's default checkout) only when told it is one.
  let shallow := trimmed (← stdoutOf "git" #["rev-parse", "--is-shallow-repository"]) == "true"
  return (sha, s!"git+file://{repoDir}?rev={sha}{if shallow then "&shallow=1" else ""}")

private def nixEval (flake attr : String) : IO String :=
  return trimmed (← stdoutOf "nix" #["eval", "--raw", s!"{flake}#{attr}.drvPath"])

private def outPaths (drv : String) : IO (Array String) := do
  let out ← stdoutOf "nix-store" #["--query", "--outputs", drv]
  return (((out.splitOn "\n").map trimmed).filter (!·.isEmpty)).toArray

private def utcNow : IO String :=
  return trimmed (← stdoutOf "date" #["-u", "+%Y-%m-%dT%H:%M:%SZ"])

private def hostFacts : IO Host := do
  let cpuinfo ← IO.FS.readFile "/proc/cpuinfo"
  let value (key : String) : Option String := (cpuinfo.splitOn "\n").findSome? fun line =>
    match line.splitOn ":" with
    | k :: v => if trimmed k == key then some (trimmed (":".intercalate v)) else none
    | _ => none
  let cpu := match value "model name" with
    | some m => m
    | none => s!"implementer {(value "CPU implementer").getD "?"} part {(value "CPU part").getD "?"}"
  let some machine := hexDigest (← IO.FS.readBinFile "/etc/machine-id")
    | throw (IO.userError "cannot digest /etc/machine-id")
  let uname := trimmed (← stdoutOf "uname" #["-a"])
  let nix := trimmed (← stdoutOf "nix" #["--version"])
  return { uname, cpu, nix, machine }

/-- The seed: the outputs of fixed-output derivations some derivation of the closure runs as its
builder, and every fixed-output input of such a derivation. Derived from the graph. -/
private def seedOf (ds : Array Derivation) (infos : Std.HashMap String PathInfo) : Array SeedPath := Id.run do
  let byDrv : Std.HashMap String Derivation := ds.foldl (init := {}) fun m d => m.insert d.drv d
  let mut chosen : Array String := #[]
  for d in ds do
    if d.builder.startsWith "builtin:" then continue
    let builderRoot := match storeRoot (FilePath.mk d.builder) with
      | .ok r => r.toString
      | .error _ => ""
    let fixedInputs := d.inputs.filterMap fun i => (byDrv.get? i).filter (·.fixed)
    if fixedInputs.any (·.outputs.contains builderRoot) then
      chosen := chosen ++ fixedInputs.map (·.drv)
  let unique := chosen.toList.eraseDups.toArray.qsort (· < ·)
  return unique.flatMap fun drv =>
    ((byDrv.get? drv).map (·.outputs)).getD #[] |>.map fun p =>
      { drv, path := p, narHash := ((infos.get? p).map (·.narHash)).getD "not valid" }

structure Options where
  system : String
  out : FilePath
  journal : FilePath
  jobs : Nat := 2
  cores : Nat := 4
  /-- At most this many rebuilds in this invocation; the rest stay `not-run` (incomplete). -/
  maxChecks : Option Nat := none

private def realise (drvs : Array String) (jobs cores : Nat) : IO Unit := do
  -- Failures are recorded as invalid outputs below, not raised: the record lists them.
  let status ← streamed "nix" (#["build", "--no-link", "--keep-going", "--max-jobs", toString jobs,
    "--cores", toString cores] ++ drvs.map (· ++ "^*"))
  unless status == 0 do IO.eprintln s!"nix build exited {status}; invalid outputs are recorded"

private def readLinkTarget (link : FilePath) : IO (Option FilePath) := do
  if ← link.pathExists then return some (← IO.FS.realPath link) else return none

/-- Corpus programs: the slice-0 programs the committed images of this system were built from. -/
private def corpus (repo : FilePath) (system : String) : IO (Array (String × String × FilePath)) := do
  let dir := repo / "tests/golden/native_image" / system
  let names : Array String := (← dir.readDir).map (·.fileName)
  let images := (names.filter (·.endsWith ".exe")).qsort (· < ·)
  images.mapM fun (image : String) => do
    let parts := ((image.splitOn ".exe").head!).splitOn "-"
    ensure (parts.length == 2) s!"unexpected committed image name {image}"
    return (parts[0]!, parts[1]!, dir / image)

structure CliRun where
  status : UInt32
  stdout : String
  stderr : String
  files : Array (String × String)

private def cliBuild (cli : FilePath) (source work : FilePath) : IO CliRun := do
  if ← work.pathExists then IO.FS.removeDirAll work
  IO.FS.createDirAll work
  let name := source.fileName.get!
  IO.FS.writeBinFile (work / name) (← IO.FS.readBinFile source)
  let out ← run cli.toString #["build", name, "-o", "out"] (some work)
  let files ← if ← (work / "out").pathExists then treeDigests (work / "out") else pure #[]
  let some so := hexDigest out.stdout.toUTF8 | throw (IO.userError "digest")
  let some se := hexDigest out.stderr.toUTF8 | throw (IO.userError "digest")
  return ⟨out.exitCode, so, se, files⟩

def record (o : Options) : IO UInt32 := do
  let started ← utcNow
  let repoDir ← IO.currentDir
  let (sha, flake) ← pinnedFlake
  let host ← hostFacts
  IO.eprintln s!"recording {o.system} at {sha} on {host.uname}"
  let toolchainDrv ← nixEval flake s!"packages.{o.system}.toolchain-from-source"
  let ds ← closure toolchainDrv
  IO.eprintln s!"{ds.size} derivations in the closure of {toolchainDrv}"
  realise (ds.map (·.drv)) o.jobs o.cores
  let allOutputs := ds.flatMap (·.outputs)
  let invalid ← invalidPaths allOutputs
  let infos ← pathInfos (allOutputs.filter (!invalid.contains ·))
  -- Rebuild every derivation that is not fixed-output and whose outputs are valid.
  let done ← readJournal o.journal
  -- A failed rebuild observed nothing, so it is tried again.
  let observed (drv : String) : Bool := match done.get? drv with
    | some .identical | some (.different _) => true
    | _ => false
  let pending := ds.filter fun d =>
    !d.fixed && !observed d.drv && d.outputs.all (!invalid.contains ·)
  let pending := match o.maxChecks with
    | some n => pending.extract 0 n
    | none => pending
  let counter ← IO.mkRef 0
  let tasks ← (List.range o.jobs).toArray.mapM fun i => do
    let mine := (pending.zipIdx.filter (·.2 % o.jobs == i)).map (·.1)
    IO.asTask (prio := .dedicated) (worker o.journal i mine o.cores pending.size counter)
  let mut checks := done
  for t in tasks do
    for (drv, c) in ← IO.ofExcept (← IO.wait t) do checks := checks.insert drv (strongest (checks.get? drv) c)
  let derivations := ds.map fun d =>
    let outputs := d.outputs.filterMap fun p => (infos.get? p).map (p, ·)
    ({ drv := d.drv, fixed := d.fixed
       outputs := if outputs.size == d.outputs.size then outputs else #[]
       check := if d.fixed then .notRun else (checks.get? d.drv).getD .notRun } : Entry)
  -- The same build with the release archive's Lean, from this commit.
  let cachedPackage ← nixEval flake s!"packages.{o.system}.concrete"
  let cachedCheck ← nixEval flake s!"checks.{o.system}.native-tool-policy"
  realise #[cachedPackage, cachedCheck] o.jobs o.cores
  let cachedOuts ← outPaths cachedPackage
  let cachedOut := (cachedOuts.find? (!·.endsWith "-fixtures")).map FilePath.mk
  let cachedFixtures := (cachedOuts.find? (·.endsWith "-fixtures")).map FilePath.mk
  let cachedCheckOut := ((← outPaths cachedCheck)[0]?).map FilePath.mk
  let toolchainOut := ((← outPaths toolchainDrv)[0]?).map FilePath.mk
  let fs (name : String) : IO (Option FilePath) := match toolchainOut with
    | some t => readLinkTarget (t / name)
    | none => pure none
  let treeOf (p : Option FilePath) : IO (Array (String × String)) := match p with
    | some p => do if ← p.pathExists then treeDigests p else pure #[]
    | none => pure #[]
  let mut artifacts := #[]
  for (label, cached, fromSource) in [("package", cachedOut, ← fs "concrete"),
      ("fixtures", cachedFixtures, ← fs "fixtures"), ("policy-check", cachedCheckOut, ← fs "check")] do
    artifacts := artifacts ++ pairTrees label (← treeOf cached) (← treeOf fromSource)
  -- The corpus through each installed CLI, in the same directory so that paths cannot differ.
  let programs ← corpus repoDir o.system
  let work := o.journal / "corpus"
  let mut goldens := #[]
  let mut runs : Array (String × Option CliRun × Option CliRun) := #[]
  for program in (programs.map (·.1)).toList.eraseDups do
    let source := repoDir / "tests/slice0" / (program ++ ".con")
    let side (pkg : Option FilePath) : IO (Option CliRun) := match pkg with
      | some p => do
        if ← (p / "bin/concrete").pathExists then some <$> cliBuild (p / "bin/concrete") source (work / program)
        else pure none
      | none => pure none
    let c ← side cachedOut
    let f ← side (← fs "concrete")
    runs := runs.push (program, c, f)
    -- The CLI builds the checked route only and refuses the unchecked-route programs (trap.con), whose
    -- images the policy check compares with the committed ones instead.
    if (c.map (·.files.isEmpty)).getD true && (f.map (·.files.isEmpty)).getD true then continue
    for (p, backend, image) in programs do
      unless p == program do continue
      let built (r : Option CliRun) := r.bind fun r => (r.files.find? (·.1 == backend ++ ".exe")).map (·.2)
      goldens := goldens.push {
        image := s!"{o.system}/{program}-{backend}.exe", golden := (← digest image)
        cached := built c, fromSource := built f }
  for (program, c, f) in runs do
    let facts (r : Option CliRun) : Array (String × String) := match r with
      | some r => #[("exit", toString r.status), ("stdout", r.stdout), ("stderr", r.stderr)] ++
          r.files.map fun (n, d) => ("out/" ++ n, d)
      | none => #[]
    artifacts := artifacts ++ pairTrees s!"corpus/{program}" (facts c) (facts f)
  let finished ← utcNow
  let r : Record := {
    repo := sha, system := o.system, host, started, finished, toolchain := toolchainDrv
    seed := seedOf ds infos, derivations, artifacts, goldens }
  IO.FS.writeFile o.out (r.encode.pretty ++ "\n")
  for s in r.seed do IO.println s!"seed: {s.path} {s.narHash}"
  for f in r.findings do IO.println s!"FINDING: {f}"
  for i in r.incomplete do IO.println s!"INCOMPLETE: {i}"
  IO.println s!"record {o.out}: {r.findings.size} findings, {r.incomplete.size} incomplete"
  return if !r.incomplete.isEmpty then 2 else if !r.findings.isEmpty then 1 else 0

/-! ## Controls -/

private def mutate (j : Json) (key : String) (f : Json → Json) : Json :=
  match j with
  | .obj kvs => match kvs.get? key with
    | some v => .obj (kvs.insert key (f v))
    | none => j
  | _ => j

/-- The planted-nondeterminism control and the record controls. `recordPath` is a record this tool
wrote; every record control alters that real record. -/
def control (system recordPath : String) : IO UInt32 := do
  let (_, flake) ← pinnedFlake
  -- 1. The plant: the overlay's musl writes random bytes. Its unplanted musl is the policy's sysroot.
  let toolchainDrv ← nixEval flake s!"packages.{system}.toolchain-from-source"
  let ds ← closure toolchainDrv
  let muslDrv ← nixEval flake s!"legacyPackages.{system}.toolchainControls.musl"
  let plantedDrv ← nixEval flake s!"legacyPackages.{system}.toolchainControls.planted-musl"
  let some musl := ds.find? (·.drv == muslDrv)
    | throw (IO.userError s!"the control's musl {muslDrv} is not in the toolchain closure")
  ensure (plantedDrv != muslDrv) "the overlay did not change musl"
  realise #[muslDrv, plantedDrv] 1 4
  let planted ← withOutputs ⟨plantedDrv, "", false, #[], #[]⟩
  let unplantedResult ← checkDerivation musl 4
  ensure (unplantedResult == .identical) s!"control: the unplanted musl rebuild was {unplantedResult.label}"
  let plantedResult ← checkDerivation planted 4
  let .different rebuilt := plantedResult
    | throw (IO.userError s!"control: the planted nondeterminism was not detected ({plantedResult.label})")
  IO.println s!"planted nondeterminism detected: {rebuilt.toList}"
  -- 2. Record controls, each on the real record with one alteration.
  let raw ← IO.FS.readFile recordPath
  let j ← IO.ofExcept (Json.parse raw)
  let r ← IO.ofExcept (Record.decode j)
  let refuses (what : String) (altered : Json) (diagnostic : String) : IO Unit :=
    match Record.decode altered with
    | .ok _ => throw (IO.userError s!"control: {what} was accepted")
    | .error e => ensure (has e diagnostic) s!"control: {what} refused with '{e}', expected '{diagnostic}'"
  refuses "another version" (mutate j "version" fun _ => toJson (recordVersion + 1))
    "unsupported toolchain record version"
  refuses "another format" (mutate j "format" fun _ => "concrete-toolchain-recorc") "not a toolchain record"
  refuses "an extra field" (match j with | .obj kvs => .obj (kvs.insert "extra" Json.null) | _ => j)
    "expected fields"
  refuses "a duplicate derivation" (mutate j "derivations" fun
      | .arr ds => .arr (ds.push ds[0]!)
      | v => v) "duplicate derivation"
  refuses "a dropped finding" (mutate j "findings" fun _ => toJson #["planted"])
    "stored findings differ"
  match compare r r with
  | .ok _ => throw (IO.userError "control: a record compared with itself was accepted as two hosts")
  | .error e => ensure (has e "same host") s!"control: self-comparison refused with '{e}'"
  -- Another host: the same record under another machine identity, then with one NAR hash changed.
  let other := { r with host := { r.host with machine := r.host.machine ++ "-other" } }
  let base ← IO.ofExcept (compare r other)
  let some victim := r.derivations.find? (!·.outputs.isEmpty)
    | throw (IO.userError "control: the record has no valid output")
  let (path, info) := victim.outputs[0]!
  let changed := { other with derivations := other.derivations.map fun e =>
    if e.drv == victim.drv then
      { e with outputs := e.outputs.map fun (p, i) =>
        if p == path then (p, { i with narHash := "sha256-planted" }) else (p, i) }
    else e }
  let found ← IO.ofExcept (compare r changed)
  let extra := found.filter (!base.contains ·)
  ensure (extra == #[s!"NAR hash differs across hosts: {path}: {info.narHash} vs sha256-planted"])
    s!"control: one changed NAR hash produced {extra}"
  IO.println "record controls passed"
  return 0

private def parseOptions (args : List String) (o : Options) : Except String Options :=
  match args with
  | [] => .ok o
  | "--jobs" :: n :: rest => do
    let some j := n.toNat?.filter (· > 0) | .error "--jobs needs a positive number"
    parseOptions rest { o with jobs := j }
  | "--cores" :: n :: rest => do
    let some c := n.toNat?.filter (· > 0) | .error "--cores needs a positive number"
    parseOptions rest { o with cores := c }
  | "--max-checks" :: n :: rest => do
    let some m := n.toNat? | .error "--max-checks needs a number"
    parseOptions rest { o with maxChecks := some m }
  | "--journal" :: d :: rest => parseOptions rest { o with journal := d }
  | other :: _ => .error s!"unknown option {other}"

end Concrete.QualifyToolchain

open Concrete.QualifyToolchain in
def main (args : List String) : IO UInt32 := do
  match args with
  | "record" :: system :: out :: rest =>
    let o ← IO.ofExcept (parseOptions rest { system, out, journal := FilePath.mk out |>.withExtension "journal" })
    record o
  | ["compare", a, b] =>
    let ra ← Record.read a
    let rb ← Record.read b
    let found ← IO.ofExcept (compare ra rb)
    for f in found do IO.println s!"FINDING: {f}"
    IO.println s!"{ra.system} at {ra.repo}: {found.size} findings across the two hosts"
    return if found.isEmpty then 0 else 1
  | ["control", system, recordPath] => control system recordPath
  | _ =>
    IO.eprintln "usage: qualify-toolchain record SYSTEM RECORD.json [--jobs N] [--cores N] [--max-checks N] [--journal DIR]\n       qualify-toolchain compare FIRST.json SECOND.json\n       qualify-toolchain control SYSTEM RECORD.json"
    return 3
