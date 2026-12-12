import NativePolicy

/-!
# From-source toolchain qualification (ROADMAP R-0761)

A host tool, run outside any Nix build because it drives the Nix daemon. Each run's results are
test evidence, not proofs.

`record` (run on one host, from a clean checkout of the exact commit):
1. Evaluates `packages.<system>.toolchain-from-source` (nix/toolchain-from-source.nix) at that commit
   and reads its whole derivation closure, which is the toolchain: no list of tools is written here.
   The closure's plain store inputs (`inputs.srcs`: builder scripts, patches) are recorded too.
2. Realises every derivation of the closure with binary substituters disabled
   (`--option substituters ''`), so an output this store lacks is built here, never downloaded.
   Every output that this realisation added must be registered as built here (`ultimate`, no
   signature); one that is not is a finding.
3. Rebuilds every derivation that is not fixed-output with `nix-store --realise --check`, again with
   substituters disabled: the daemon builds it again in its sandbox from its inputs and compares the
   new output with the stored one, whatever its origin. Each observation is journaled with this
   host's identity and the NAR hashes of the outputs it was compared with, and is credited only on
   the same host to outputs with the same NAR hashes. Every derivation equal to its rebuild,
   inductively from the seed, means the closure equals what a build with no binary substituter would
   produce on this host. Fixed-output derivations (sources, pinned by hash) are not rebuilt.
4. Names the bootstrap seed (the outputs of fixed-output derivations some derivation of the closure
   runs as its builder, with every fixed-output input of that derivation) and lists every
   fixed-output output and plain store input that contains an ELF or Mach-O file. Both must equal
   the committed inventory `nix/toolchain-seed.json`.
5. Compares the `concrete` package, its fixtures and the policy check built with Lean from source
   with those built with the release archive's Lean (`packages.<system>.concrete`,
   `checks.<system>.native-tool-policy`) file by file, and builds every slice-0 corpus program with
   both installed CLIs and compares their results with each other and, for the checked-route
   programs the CLI builds, with the committed images.
6. Writes the record: format and version, the commit and its tree, the host, the times, the seed,
   the binary inputs, every derivation and plain input, every comparison, and the findings and
   incomplete observations derived from them. A difference is a finding; nothing is normalised away.

`compare A B` (run in a clean checkout of the recorded tree) refuses a record that does not cover
what that checkout determines (the toolchain derivation, its whole closure and plain inputs, every
corpus program and committed image), then compares the two hosts' records: every output's NAR hash,
every plain input, the seed and every artifact digest. `control` runs the controls: the substituter
probe, the planted nondeterminism through the record's own path, the journal's binding, and the
record decoder, coverage and comparison on a real record.
-/

open Lean System Concrete.NativePolicy

namespace Concrete.QualifyToolchain

/-- The record format this tool writes and the only one it reads (fail closed on any other). -/
def recordFormat : String := "concrete-toolchain-record"
def recordVersion : Nat := 2

/-- Nix options of every realisation and rebuild: no binary substituter, so a missing output is
built by this host's daemon. An untrusted user may set this (it is a subset of the trusted
substituters); the substituter probe in `control` shows the daemon honours it. -/
def noSubstituters : Array String := #["--option", "substituters", ""]

/-! ## Processes -/

private def run (cmd : String) (args : Array String) (cwd : Option FilePath := none) :
    IO IO.Process.Output :=
  withContext s!"run {commandContext cmd args cwd}" (IO.Process.output { cmd, args, cwd })

private def stdoutOf (cmd : String) (args : Array String) (cwd : Option FilePath := none) : IO String := do
  checkedOutput (commandContext cmd args cwd) (← run cmd args cwd)

private def trimmed (s : String) : String := s.trimAscii.toString

private def nonEmptyLines (s : String) : Array String :=
  (((s.splitOn "\n").map trimmed).filter (!·.isEmpty)).toArray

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

private def sorted (xs : Array String) : Array String := xs.qsort (· < ·)

/-! ## Well-formed values -/

/-- A store object path: `/nix/store/<32 base-32 characters>-<name>` and nothing below it. -/
def isStorePath (p : String) : Bool :=
  match storeRoot (FilePath.mk p) with
  | .ok root => root.toString == p
  | .error _ => false

/-- A NAR hash as `nix path-info` prints it: `sha256-` and 44 characters of padded base64. -/
def isNarHash (h : String) : Bool :=
  let b64 := (h.drop 7).toString
  h.startsWith "sha256-" && b64.length == 44 && b64.endsWith "=" &&
    (b64.dropEnd 1).toString.all fun c => c.isAlphanum || c == '+' || c == '/'

private def isCommit (s : String) : Bool := s.length == 40 && s.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')

/-! ## Derivation closure -/

structure Derivation where
  drv : String
  builder : String
  fixed : Bool
  /-- Input derivations. -/
  inputs : Array String
  /-- Plain store inputs (`inputs.srcs`): files the evaluation copied into the store. -/
  sources : Array String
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
    let inputs ← d.getObjVal? "inputs"
    let drvInputs ← (← inputs.getObjVal? "drvs").getObj?
    let srcs : Array String ← field inputs "srcs"
    result := result.push {
      drv := storePath name, builder, fixed
      inputs := sorted (drvInputs.toList.map fun (n, _) => storePath n).toArray
      sources := sorted (srcs.map storePath)
      outputs := if paths.length == outs.toList.length then sorted paths.toArray else #[] }
  return result.qsort (·.drv < ·.drv)

private def outPaths (drv : String) : IO (Array String) := do
  return sorted (nonEmptyLines (← stdoutOf "nix-store" #["--query", "--outputs", drv]))

/-- Fill the output paths the derivation listing omits (fixed-output derivations). -/
private def withOutputs (d : Derivation) : IO Derivation := do
  if !d.outputs.isEmpty then return d
  let paths ← outPaths d.drv
  ensure (!paths.isEmpty) s!"no outputs for {d.drv}"
  return { d with outputs := paths }

private def closureOf (drv : String) : IO (Array Derivation) := do
  let raw ← stdoutOf "nix" #["derivation", "show", "--recursive", drv]
  let ds ← IO.ofExcept ((parseClosure raw).mapError (s!"derivation closure of {drv}: " ++ ·))
  ds.mapM withOutputs

private def sourcesOf (ds : Array Derivation) : Array String :=
  sorted (ds.flatMap (·.sources)).toList.eraseDups.toArray

/-! ## Store facts -/

structure PathInfo where
  narHash : String
  signers : Array String
  builtLocally : Bool
  deriving Inhabited, BEq

private def invalidPaths (paths : Array String) : IO (Std.HashSet String) := do
  if paths.isEmpty then return {}
  let out ← stdoutOf "nix-store" (#["--check-validity", "--print-invalid"] ++ paths)
  return Std.HashSet.ofArray (nonEmptyLines out)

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
    let (status, stderr) ← runCheck (#["--realise", "--check", "--keep-failed", "--cores",
      toString cores] ++ noSubstituters ++ #[d.drv])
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

private def checkToJson : Check → Json
  | .identical => Json.mkObj [("result", toJson "identical")]
  | .different r => Json.mkObj [("result", toJson "different"),
      ("rebuilt", Json.mkObj (r.toList.map fun (p, h) => (p, toJson h)))]
  | .failed log => Json.mkObj [("result", toJson "failed"), ("log", toJson log)]
  | .notRun => Json.mkObj [("result", toJson "not-run")]

private def checkOfJson (j : Json) : Except String Check := do
  let label : String ← field j "result"
  match label with
  | "identical" => fields j ["result"]; return .identical
  | "not-run" => fields j ["result"]; return .notRun
  | "failed" => fields j ["result", "log"]; return .failed (← field j "log")
  | "different" =>
    fields j ["result", "rebuilt"]
    let r ← (← j.getObjVal? "rebuilt").getObj?
    let pairs ← r.toList.mapM fun (p, h) => do
      let h ← h.getStr?
      require (isStorePath p && isNarHash h) s!"malformed rebuilt output {p}: {h}"
      return (p, h)
    require (!pairs.isEmpty) "a different check names no output"
    return .different pairs.toArray
  | other => throw s!"unknown check result {other}"

/-! ## Journal: observations bound to a host and to the bytes they compared -/

/-- One rebuild check as observed: the host that ran it, the NAR hash of every output the rebuild
was compared with (read just before the check), the result and its time. -/
structure Observation where
  drv : String
  host : String
  narHashes : Array (String × String)
  check : Check
  checked : String
  deriving Inhabited, BEq

private def hashesJson (hs : Array (String × String)) : Json :=
  Json.mkObj (hs.toList.map fun (p, h) => (p, toJson h))

def Observation.encode (o : Observation) : Json :=
  Json.mkObj [("drv", toJson o.drv), ("host", toJson o.host), ("narHashes", hashesJson o.narHashes),
    ("check", checkToJson o.check), ("checked", toJson o.checked)]

private def hashesOfJson (j : Json) : Except String (Array (String × String)) := do
  let pairs ← (← j.getObj?).toList.mapM fun (p, h) => do
    let h ← h.getStr?
    require (isStorePath p && isNarHash h) s!"malformed output {p}: {h}"
    return (p, h)
  return pairs.toArray

def Observation.decode (j : Json) : Except String Observation := do
  fields j ["drv", "host", "narHashes", "check", "checked"]
  let drv : String ← field j "drv"
  require (isStorePath drv && drv.endsWith ".drv") s!"not a derivation path: {drv}"
  let narHashes ← hashesOfJson (← j.getObjVal? "narHashes")
  require (!narHashes.isEmpty) s!"{drv}: an observation names no output"
  let check ← checkOfJson (← j.getObjVal? "check")
  require (check != .notRun) s!"{drv}: a journal holds observations, not `not-run`"
  return { drv, host := (← field j "host"), narHashes, check, checked := (← field j "checked") }

/-- Two results for one derivation: an observed difference outranks an identical rebuild, and any
observation outranks a failure, so a retried failure counts and a difference is never forgotten. -/
private def stronger (a b : Observation) : Observation :=
  match a.check, b.check with
  | .different _, _ => a
  | _, .different _ => b
  | .identical, _ => a
  | _, _ => b

/-- The observations credited on `host`: those it made itself whose NAR hashes are exactly the
current ones of the derivation's outputs (`current drv` is `none` when an output is not valid). A
journal copied from another machine, or an observation of bytes the store no longer holds (an
output collected and fetched or built again with other contents), is not credited, so that
derivation is checked again. -/
def credit (host : String) (current : String → Option (Array (String × String)))
    (observations : Array Observation) : Std.HashMap String Observation :=
  observations.foldl (init := {}) fun m o =>
    if o.host == host && current o.drv == some o.narHashes then
      m.insert o.drv (match m.get? o.drv with | some p => stronger p o | none => o)
    else m

/-- Every observation in the journal directory, from any host. Each invocation writes its own
files, so a final line without its line feed (an interrupted write) is the end of a file nobody
appends to: it is dropped and that derivation is checked again. Any other malformed line is
refused. -/
def readJournal (dir : FilePath) : IO (Array Observation) := do
  IO.FS.createDirAll dir
  let mut out := #[]
  let files := sorted ((← dir.readDir).map (·.path.toString) |>.filter (·.endsWith ".jsonl"))
  for path in files do
    let lines := (← IO.FS.readFile path).splitOn "\n"
    -- `lines.getLast!` is the text after the final line feed: empty unless the write was cut.
    for line in lines.dropLast do
      out := out.push (← IO.ofExcept ((Json.parse line >>= Observation.decode).mapError
        (s!"journal {path}: " ++ ·)))
  return out

/-- A new journal file of one worker of one invocation: never one an earlier invocation wrote. -/
def openJournal (dir : FilePath) (invocation : String) (index : Nat) : IO IO.FS.Handle := do
  IO.FS.createDirAll dir
  IO.FS.Handle.mk (dir / s!"{invocation}-worker-{index}.jsonl") .writeNew

private def utcNow : IO String :=
  return trimmed (← stdoutOf "date" #["-u", "+%Y-%m-%dT%H:%M:%SZ"])

private def currentHashes (d : Derivation) : IO (Option (Array (String × String))) := do
  if !(← invalidPaths d.outputs).isEmpty then return none
  let infos ← pathInfos d.outputs
  return some (d.outputs.map fun p => (p, (infos.get? p).get!.narHash))

private def worker (handle : IO.FS.Handle) (host : String) (todo : Array Derivation) (cores : Nat)
    (total : Nat) (counter : IO.Ref Nat) : IO (Array Observation) := do
  let mut results := #[]
  for d in todo do
    let some narHashes ← currentHashes d
      | IO.eprintln s!"outputs no longer valid, not checked: {d.drv}"
    let check ← checkDerivation d cores
    let o : Observation := { drv := d.drv, host, narHashes, check, checked := ← utcNow }
    handle.putStrLn o.encode.compress
    handle.flush
    let n ← counter.modifyGet fun n => (n + 1, n + 1)
    IO.eprintln s!"[{n}/{total}] {check.label} {d.drv}"
    results := results.push o
  return results

/-! ## Artifacts -/

private def digest (path : FilePath) : IO String := do
  let (_, some d) ← readWithDigest path false | throw (IO.userError s!"cannot digest {path}")
  return d

/-- Every entry of a store output or a build directory, by relative name: a file's SHA-256, a
symbolic link's target as written, or the kind of any other entry, so that a type change is a
difference too. -/
private partial def treeDigests (root : FilePath) (rel : String := "") :
    IO (Array (String × String)) := do
  let here := if rel.isEmpty then root else root / rel
  let m ← here.symlinkMetadata
  match m.type with
  | .file => return #[(rel, ← digest here)]
  | .dir =>
    let entries := sorted ((← here.readDir).map (·.fileName))
    let mut out := #[]
    for e in entries do
      out := out ++ (← treeDigests root (if rel.isEmpty then e else rel ++ "/" ++ e))
    return out
  | .symlink => return #[(rel, s!"symlink to {trimmed (← stdoutOf "readlink" #[here.toString])}")]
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
  let names := sorted (cached.map (·.1) ++ fromSource.map (·.1)).toList.eraseDups.toArray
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

/-! ## Binary inputs -/

/-- ELF, and Mach-O thin (both byte orders, 32 and 64 bit) and fat headers. -/
private def binaryMagics : Array ByteArray :=
  #[⟨#[0x7f, 0x45, 0x4c, 0x46]⟩, ⟨#[0xfe, 0xed, 0xfa, 0xce]⟩, ⟨#[0xfe, 0xed, 0xfa, 0xcf]⟩,
    ⟨#[0xce, 0xfa, 0xed, 0xfe]⟩, ⟨#[0xcf, 0xfa, 0xed, 0xfe]⟩, ⟨#[0xca, 0xfe, 0xba, 0xbe]⟩]

/-- The number of regular files under `path` (or `path` itself) that start with a binary header.
Archives are not opened: a binary inside a compressed source tarball is not seen. -/
private partial def binaryCount (path : FilePath) : IO Nat := do
  let m ← path.symlinkMetadata
  match m.type with
  | .file =>
    let h ← IO.FS.Handle.mk path .read
    let head ← h.read 4
    return if binaryMagics.contains head then 1 else 0
  | .dir => (← path.readDir).foldlM (init := 0) fun n e => return n + (← binaryCount e.path)
  | _ => return 0

/-! ## Seed inventory -/

structure InventoryEntry where
  path : String
  narHash : String
  /-- Files with a binary header in it (0 for a seed path without one, such as a source tree). -/
  binaries : Nat
  deriving Inhabited, BEq

/-- The committed inventory of one system: the seed, and the other inputs that hold binary files
as data (test inputs of a source tree), each named with what it is. -/
structure Inventory where
  seed : Array InventoryEntry
  binaryData : Array InventoryEntry
  deriving Inhabited

def inventoryFile : String := "nix/toolchain-seed.json"

private def inventoryEntry (j : Json) (withNote : Bool) : Except String InventoryEntry := do
  fields j (["path", "narHash", "binaries"] ++ if withNote then ["contents"] else [])
  let path : String ← field j "path"
  let narHash : String ← field j "narHash"
  require (isStorePath path && isNarHash narHash) s!"malformed inventory entry {path}: {narHash}"
  return { path, narHash, binaries := (← field j "binaries") }

/-- The inventory of `system`, or `none` when the file has none for it yet. -/
def Inventory.parse (raw : String) (system : String) : Except String (Option Inventory) := do
  let j ← Json.parse raw
  fields j ["format", "version", "systems"]
  require ((← field (α := String) j "format") == "concrete-toolchain-seed") "not a seed inventory"
  require ((← field (α := Nat) j "version") == 1) "unsupported seed inventory version"
  let systems ← (← j.getObjVal? "systems").getObj?
  let some s := systems.get? system | return none
  fields s ["seed", "binaryData"]
  let seed ← (← field (α := Array Json) s "seed").mapM (inventoryEntry · false)
  let binaryData ← (← field (α := Array Json) s "binaryData").mapM (inventoryEntry · true)
  return some { seed, binaryData }

/-! ## Record -/

structure Host where
  uname : String
  cpu : String
  nix : String
  /-- SHA-256 of `/etc/machine-id` and the host name: tells hosts apart without publishing the
  identifier, and tells apart clones of one image that were given their own names. -/
  machine : String
  deriving Inhabited, BEq

structure Entry where
  drv : String
  fixed : Bool
  /-- Every output path, with its NAR hash when it is valid. -/
  outputs : Array (String × Option String)
  /-- `not-run` for a fixed-output derivation; otherwise the credited observation, if any. -/
  check : Check
  /-- When the credited observation was made. -/
  checked : Option String
  deriving Inhabited, BEq

structure SeedPath where
  drv : String
  path : String
  narHash : String
  deriving Inhabited, BEq

structure Record where
  repo : String
  /-- The commit's tree: what the evaluation read, unchanged when a commit is re-stamped. -/
  tree : String
  system : String
  host : Host
  started : String
  finished : String
  toolchain : String
  seed : Array SeedPath
  /-- Fixed-output outputs and plain inputs holding binary files, with the number of such files. -/
  binaries : Array (String × Nat)
  derivations : Array Entry
  sources : Array (String × String)
  /-- Outputs this run's realisation added that are not registered as built here. -/
  substituted : Array String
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
        let stored := ((e.outputs.find? (·.1 == path)).bind (·.2)).getD "unknown"
        out := out.push s!"rebuild differs from the stored output: {path} ({e.drv}): stored {stored}, rebuilt {h}"
  for p in r.substituted do
    out := out.push s!"realised with substituters disabled but not registered as built here: {p}"
  for a in r.artifacts do
    unless a.cached == a.fromSource && a.cached.isSome do
      out := out.push s!"cached-toolchain and from-source builds differ: {a.name}: {absent a.cached} vs {absent a.fromSource}"
  for g in r.goldens do
    for (side, d) in [("cached-toolchain", g.cached), ("from-source", g.fromSource)] do
      unless d == some g.golden do
        out := out.push s!"{side} image differs from the committed image: {g.image}: {absent d} vs {g.golden}"
  return out

/-- Observations a record lacks: a rebuild that failed or was not credited, an output that is not
valid. -/
def Record.incomplete (r : Record) : Array String := Id.run do
  let mut out := #[]
  for e in r.derivations do
    match e.check with
    | .failed log => out := out.push s!"rebuild failed: {e.drv}: {log}"
    | .notRun => unless e.fixed do out := out.push s!"rebuild not run: {e.drv}"
    | _ => pure ()
    for (p, h) in e.outputs do
      if h.isNone then out := out.push s!"output not valid: {p} ({e.drv})"
  return out

private def optJson : Option String → Json
  | some s => toJson s
  | none => Json.null

def Record.encode (r : Record) : Json :=
  Json.mkObj [
    ("format", toJson recordFormat), ("version", toJson recordVersion), ("repo", toJson r.repo),
    ("tree", toJson r.tree), ("system", toJson r.system),
    ("host", Json.mkObj [("uname", toJson r.host.uname), ("cpu", toJson r.host.cpu),
      ("nix", toJson r.host.nix), ("machine", toJson r.host.machine)]),
    ("started", toJson r.started), ("finished", toJson r.finished), ("toolchain", toJson r.toolchain),
    ("seed", Json.arr (r.seed.map fun s =>
      Json.mkObj [("drv", toJson s.drv), ("path", toJson s.path), ("narHash", toJson s.narHash)])),
    ("binaries", Json.mkObj (r.binaries.toList.map fun (p, n) => (p, toJson n))),
    ("derivations", Json.arr (r.derivations.map fun e =>
      Json.mkObj [("drv", toJson e.drv), ("fixedOutput", toJson e.fixed),
        ("outputs", Json.mkObj (e.outputs.toList.map fun (p, h) => (p, optJson h))),
        ("check", checkToJson e.check), ("checked", optJson e.checked)])),
    ("sources", hashesJson r.sources),
    ("substituted", toJson r.substituted),
    ("artifacts", Json.arr (r.artifacts.map fun a =>
      Json.mkObj [("name", toJson a.name), ("cached", optJson a.cached),
        ("fromSource", optJson a.fromSource)])),
    ("goldens", Json.arr (r.goldens.map fun g =>
      Json.mkObj [("image", toJson g.image), ("golden", toJson g.golden), ("cached", optJson g.cached),
        ("fromSource", optJson g.fromSource)])),
    ("findings", toJson r.findings), ("incomplete", toJson r.incomplete)]

/-- The exact bytes `record` writes for a record. -/
def Record.text (r : Record) : String := r.encode.pretty ++ "\n"

private def optField (j : Json) (key : String) : Except String (Option String) := do
  match ← j.getObjVal? key with
  | .null => return none
  | v => return some (← v.getStr?)

private def unique (names : Array String) (what : String) : Except String Unit :=
  require (names.toList.eraseDups.length == names.size) s!"duplicate {what}"

/-- Strict decoding: the exact fields, this format and version, well-formed store paths, hashes and
commits, no duplicates, a fixed-output derivation never checked and a checked one with its time,
and stored findings and incomplete observations equal to the ones the contents imply. -/
def Record.decode (j : Json) : Except String Record := do
  fields j ["format", "version", "repo", "tree", "system", "host", "started", "finished", "toolchain",
    "seed", "binaries", "derivations", "sources", "substituted", "artifacts", "goldens", "findings",
    "incomplete"]
  let format : String ← field j "format"
  require (format == recordFormat) s!"not a toolchain record: format {format}"
  let version : Nat ← field j "version"
  require (version == recordVersion) s!"unsupported toolchain record version {version}"
  let repo : String ← field j "repo"
  require (isCommit repo) s!"repo is not a full commit SHA: {repo}"
  let tree : String ← field j "tree"
  require (isCommit tree) s!"tree is not a full tree id: {tree}"
  let toolchain : String ← field j "toolchain"
  require (isStorePath toolchain && toolchain.endsWith ".drv") s!"toolchain is not a derivation: {toolchain}"
  let h ← j.getObjVal? "host"
  fields h ["uname", "cpu", "nix", "machine"]
  let host : Host := ⟨(← field h "uname"), (← field h "cpu"), (← field h "nix"), (← field h "machine")⟩
  require (validDigest host.machine) "host.machine is not a SHA-256"
  let seed ← (← field (α := Array Json) j "seed").mapM fun s => do
    fields s ["drv", "path", "narHash"]
    let entry : SeedPath := { drv := (← field s "drv"), path := (← field s "path"), narHash := (← field s "narHash") }
    require (isStorePath entry.drv && isStorePath entry.path && isNarHash entry.narHash)
      s!"malformed seed entry {entry.path}"
    return entry
  let binaries ← (← (← j.getObjVal? "binaries").getObj?).toList.toArray.mapM fun (p, n) => do
    require (isStorePath p) s!"malformed binary input {p}"
    return (p, ← n.getNat?)
  let derivations ← (← field (α := Array Json) j "derivations").mapM fun e => do
    fields e ["drv", "fixedOutput", "outputs", "check", "checked"]
    let drv : String ← field e "drv"
    require (isStorePath drv && drv.endsWith ".drv") s!"not a derivation path: {drv}"
    let fixed : Bool ← field e "fixedOutput"
    let outputs ← (← (← e.getObjVal? "outputs").getObj?).toList.toArray.mapM fun (p, v) => do
      let h ← match v with
        | .null => pure none
        | v => some <$> v.getStr?
      require (isStorePath p && h.all isNarHash) s!"{drv}: malformed output {p}"
      return (p, h)
    require (!outputs.isEmpty) s!"{drv}: no outputs"
    let check ← (checkOfJson (← e.getObjVal? "check")).mapError (s!"{drv}: " ++ ·)
    let checked ← optField e "checked"
    require (!fixed || check == .notRun) s!"{drv}: a fixed-output derivation is never rebuilt"
    require ((check == .notRun) == checked.isNone) s!"{drv}: a check result and its time go together"
    return ({ drv, fixed, outputs, check, checked } : Entry)
  unique (derivations.map (·.drv)) "derivation"
  let sources ← hashesOfJson (← j.getObjVal? "sources")
  let substituted : Array String ← field j "substituted"
  require (substituted.all isStorePath) "malformed substituted path"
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
    repo, tree, system := (← field j "system"), host, started := (← field j "started")
    finished := (← field j "finished"), toolchain, seed, binaries, derivations, sources, substituted
    artifacts, goldens }
  let findings : Array String ← field j "findings"
  let incomplete : Array String ← field j "incomplete"
  require (findings == r.findings) "stored findings differ from the ones the record's contents imply"
  require (incomplete == r.incomplete)
    "stored incomplete observations differ from the ones the record's contents imply"
  return r

/-- A record's text: decoded strictly, then required to be exactly the bytes `record` writes for
it, so that a duplicate key (which the JSON parser would collapse), another key order or any other
re-encoding is refused. -/
def Record.parse (text : String) : Except String Record := do
  let r ← Record.decode (← Json.parse text)
  require (r.text == text) "not the canonical encoding of the record it decodes to (a duplicate or reordered key, or other formatting)"
  return r

/-! ## What a checkout determines -/

/-- Everything a record of `system` must cover, determined by the checked-out tree. -/
structure Expected where
  repo : String
  tree : String
  system : String
  flake : String
  toolchain : String
  closure : Array Derivation
  /-- Corpus programs with the committed images of the ones the CLI builds (checked route). -/
  programs : Array String
  goldens : Array (String × String)
  inventory : Option Inventory

/-- Why a record does not cover what the checkout determines: any reason refuses the record. -/
def Expected.gaps (e : Expected) (r : Record) : Array String := Id.run do
  let mut out := #[]
  unless r.tree == e.tree do out := out.push s!"recorded tree {r.tree}, checkout tree {e.tree}"
  unless r.system == e.system do out := out.push s!"recorded system {r.system}, expected {e.system}"
  unless r.toolchain == e.toolchain do
    out := out.push s!"recorded toolchain {r.toolchain}, checkout evaluates {e.toolchain}"
  let recorded : Std.HashMap String Entry := r.derivations.foldl (init := {}) fun m d => m.insert d.drv d
  for d in e.closure do
    match recorded.get? d.drv with
    | none => out := out.push s!"derivation of the closure not recorded: {d.drv}"
    | some x =>
      unless x.fixed == d.fixed do out := out.push s!"{d.drv}: recorded fixedOutput {x.fixed}"
      unless sorted (x.outputs.map (·.1)) == d.outputs do
        out := out.push s!"{d.drv}: recorded outputs {x.outputs.map (·.1)}, closure {d.outputs}"
  let closureDrvs := Std.HashSet.ofArray (e.closure.map (·.drv))
  for x in r.derivations do
    unless closureDrvs.contains x.drv do out := out.push s!"recorded derivation outside the closure: {x.drv}"
  unless sorted (r.sources.map (·.1)) == sourcesOf e.closure do
    out := out.push "recorded plain inputs differ from the closure's"
  let labels := #["package", "fixtures", "policy-check"] ++ e.programs.map ("corpus/" ++ ·)
  for l in labels do
    unless r.artifacts.any fun a => a.name == l || a.name.startsWith (l ++ "/") do
      out := out.push s!"no artifact recorded for {l}"
  unless sorted (r.goldens.map (·.image)) == sorted (e.goldens.map (·.1)) do
    out := out.push s!"recorded images {r.goldens.map (·.image)}, committed checked-route images {e.goldens.map (·.1)}"
  for g in r.goldens do
    unless e.goldens.contains (g.image, g.golden) do
      out := out.push s!"{g.image}: recorded committed digest {g.golden} is not the checkout's"
  return out

/-- How the record's seed and binary inputs differ from the committed inventory: findings. -/
def Expected.inventoryFindings (e : Expected) (r : Record) : Array String := Id.run do
  let some inv := e.inventory
    | return #[s!"{inventoryFile} has no inventory for {r.system}; derived seed {r.seed.map (·.path)}, binary inputs {r.binaries.toList}"]
  let mut out := #[]
  let seedPairs := sorted (r.seed.map fun s => s!"{s.path} {s.narHash}").toList.eraseDups.toArray
  let invPairs := sorted (inv.seed.map fun s => s!"{s.path} {s.narHash}")
  unless seedPairs == invPairs do out := out.push s!"seed {seedPairs} differs from the inventory's {invPairs}"
  let narOf (p : String) : Option String :=
    (r.derivations.findSome? fun d => (d.outputs.find? (·.1 == p)).bind (·.2)) <|>
      ((r.sources.find? (·.1 == p)).map (·.2))
  for (p, n) in r.binaries do
    match (inv.seed ++ inv.binaryData).find? (·.path == p) with
    | none => out := out.push s!"binary input not in the inventory: {p} ({n} binary files)"
    | some i =>
      unless i.binaries == n && narOf p == some i.narHash do
        out := out.push s!"binary input {p}: {n} binary files, NAR {absent (narOf p)}; inventory {i.binaries}, {i.narHash}"
  for i in inv.seed ++ inv.binaryData do
    unless i.binaries == 0 || r.binaries.any (·.1 == i.path) do
      out := out.push s!"inventory binary input not found in the closure: {i.path}"
  return out

/-! ## Comparing two hosts -/

/-- Every difference between two hosts' records, after refusing records that are not comparable:
another tree, system or toolchain derivation, or the same host twice. -/
def compare (a b : Record) : Except String (Array String) := do
  require (a.tree == b.tree) s!"records of different trees: {a.tree} and {b.tree}"
  require (a.system == b.system) s!"records of different systems: {a.system} and {b.system}"
  require (a.toolchain == b.toolchain) "records of different toolchain derivations"
  require (a.host.machine != b.host.machine) "both records come from the same host"
  let mut out := #[]
  for (label, r) in [("first host", a), ("second host", b)] do
    out := out ++ (r.findings ++ r.incomplete).map (s!"{label}: " ++ ·)
  let outputsOf (r : Record) : Std.HashMap String (Option String) := r.derivations.foldl (init := {})
    fun m e => e.outputs.foldl (init := m) fun m (p, h) => m.insert p h
  let oa := outputsOf a
  let ob := outputsOf b
  let paths := sorted (oa.toList.map (·.1) ++ ob.toList.map (·.1)).eraseDups.toArray
  for p in paths do
    unless oa.get? p == ob.get? p do
      out := out.push s!"NAR hash differs across hosts: {p}: {absent ((oa.get? p).join)} vs {absent ((ob.get? p).join)}"
  unless a.sources == b.sources do out := out.push "the hosts record different plain inputs"
  unless a.seed == b.seed do out := out.push "the hosts name different bootstrap seeds"
  unless a.binaries == b.binaries do out := out.push "the hosts find different binary inputs"
  let names := sorted (a.artifacts.map (·.name) ++ b.artifacts.map (·.name)).toList.eraseDups.toArray
  for n in names do
    let x := a.artifacts.find? (·.name == n)
    let y := b.artifacts.find? (·.name == n)
    for (side, f) in [("cached-toolchain", Artifact.cached), ("from-source", Artifact.fromSource)] do
      let dx := x.bind f
      let dy := y.bind f
      unless dx == dy do
        out := out.push s!"{side} artifact differs across hosts: {n}: {absent dx} vs {absent dy}"
  return out

/-- The qualification of two records' texts against the checkout: each parsed strictly and refused
unless it covers what the checkout determines, then the cross-host findings with each host's
inventory findings. The one route `compare` and its controls take. -/
def qualifyPair (e : Expected) (first second : String) : Except String (Array String) := do
  let a ← (Record.parse first).mapError (s!"first record: " ++ ·)
  let b ← (Record.parse second).mapError (s!"second record: " ++ ·)
  let gaps := (e.gaps a).map (s!"first record: " ++ ·) ++ (e.gaps b).map (s!"second record: " ++ ·)
  require gaps.isEmpty s!"records do not cover the checkout:\n{"\n".intercalate gaps.toList}"
  let inventory := (e.inventoryFindings a).map (s!"first host: " ++ ·) ++
    (e.inventoryFindings b).map (s!"second host: " ++ ·)
  return inventory ++ (← compare a b)

/-! ## Recording on this host -/

/-- The flake at the checked-out commit, which must have no uncommitted changes to tracked files. -/
private def pinnedFlake : IO (String × String × String) := do
  let repoDir ← IO.currentDir
  let sha := trimmed (← stdoutOf "git" #["rev-parse", "HEAD"])
  let tree := trimmed (← stdoutOf "git" #["rev-parse", "HEAD^{tree}"])
  let dirty ← stdoutOf "git" #["status", "--porcelain", "--untracked-files=no"]
  ensure dirty.isEmpty s!"the checkout has uncommitted changes to tracked files; record a clean commit:\n{dirty}"
  -- Nix reads a shallow clone (CI's default checkout) only when told it is one.
  let shallow := trimmed (← stdoutOf "git" #["rev-parse", "--is-shallow-repository"]) == "true"
  return (sha, tree, s!"git+file://{repoDir}?rev={sha}{if shallow then "&shallow=1" else ""}")

private def nixEval (flake attr : String) : IO String :=
  return trimmed (← stdoutOf "nix" #["eval", "--raw", s!"{flake}#{attr}.drvPath"])

/-- The programs the CLI builds: the checked route. `nix/EmitPolicyFixtures.lean` builds `answer`
on the checked route and `trap` on the unchecked one (tests/golden/native_image/README.md). -/
def checkedRoutePrograms : Array String := #["answer"]

/-- Corpus programs: the slice-0 programs the committed images of this system were built from,
each image as (program, backend, path). -/
private def corpus (repo : FilePath) (system : String) : IO (Array (String × String × FilePath)) := do
  let dir := repo / "tests/golden/native_image" / system
  let images := sorted (((← dir.readDir).map (·.fileName)).filter (·.endsWith ".exe"))
  images.mapM fun (image : String) => do
    let parts := ((image.splitOn ".exe").head!).splitOn "-"
    ensure (parts.length == 2) s!"unexpected committed image name {image}"
    return (parts[0]!, parts[1]!, dir / image)

/-- What the clean checkout in the current directory determines for `system`. -/
def Expected.load (system : String) : IO Expected := do
  let repoDir ← IO.currentDir
  let (repo, tree, flake) ← pinnedFlake
  let toolchain ← nixEval flake s!"packages.{system}.toolchain-from-source"
  let ds ← closureOf toolchain
  let images ← corpus repoDir system
  let programs := (images.map (·.1)).toList.eraseDups.toArray
  let goldens ← (images.filter (checkedRoutePrograms.contains ·.1)).mapM fun (p, b, path) => do
    return (s!"{system}/{p}-{b}.exe", ← digest path)
  let inventory ← IO.ofExcept ((Inventory.parse (← IO.FS.readFile (repoDir / inventoryFile)) system).mapError
    (s!"{inventoryFile}: " ++ ·))
  return { repo, tree, system, flake, toolchain, closure := ds, programs, goldens, inventory }

private def hostFacts : IO Host := do
  let cpuinfo ← IO.FS.readFile "/proc/cpuinfo"
  let value (key : String) : Option String := (cpuinfo.splitOn "\n").findSome? fun line =>
    match line.splitOn ":" with
    | k :: v => if trimmed k == key then some (trimmed (":".intercalate v)) else none
    | _ => none
  let cpu := match value "model name" with
    | some m => m
    | none => s!"implementer {(value "CPU implementer").getD "?"} part {(value "CPU part").getD "?"}"
  let name := trimmed (← stdoutOf "uname" #["-n"])
  let some machine := hexDigest ((← IO.FS.readBinFile "/etc/machine-id") ++ ("\n" ++ name).toUTF8)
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
  let unique := sorted chosen.toList.eraseDups.toArray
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

/-- Build what is missing, with substituters disabled. -/
def realise (drvs : Array String) (jobs cores : Nat) : IO Unit := do
  -- Failures are recorded as invalid outputs below, not raised: the record lists them.
  let status ← streamed "nix" (#["build", "--no-link", "--keep-going", "--max-jobs", toString jobs,
    "--cores", toString cores] ++ noSubstituters ++ drvs.map (· ++ "^*"))
  unless status == 0 do IO.eprintln s!"nix build exited {status}; invalid outputs are recorded"

/-- Of `paths`, those valid now that were not before and are not registered as built here. -/
private def notBuiltHere (paths : Array String) (before : Std.HashSet String) : IO (Array String) := do
  let after ← invalidPaths paths
  let added := paths.filter fun p => before.contains p && !after.contains p
  let infos ← pathInfos added
  return sorted (added.filter fun p => match infos.get? p with
    | some i => !(i.builtLocally && i.signers.isEmpty)
    | none => true)

private def readLinkTarget (link : FilePath) : IO (Option FilePath) := do
  if ← link.pathExists then return some (← IO.FS.realPath link) else return none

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

/-- An invocation's name in the journal: its start time and process id. -/
private def invocationName : IO String := do
  let t := trimmed (← stdoutOf "date" #["-u", "+%Y%m%dT%H%M%SZ"])
  return s!"{t}-{← IO.Process.getPID}"

def record (o : Options) : IO UInt32 := do
  let started ← utcNow
  let repoDir ← IO.currentDir
  let e ← Expected.load o.system
  let host ← hostFacts
  IO.eprintln s!"recording {o.system} at {e.repo} (tree {e.tree}) on {host.uname}"
  let ds := e.closure
  IO.eprintln s!"{ds.size} derivations in the closure of {e.toolchain}"
  let allOutputs := ds.flatMap (·.outputs)
  let before ← invalidPaths allOutputs
  realise (ds.map (·.drv)) o.jobs o.cores
  let invalid ← invalidPaths allOutputs
  let substituted ← notBuiltHere (ds.filter (!·.fixed) |>.flatMap (·.outputs)) before
  let infos ← pathInfos (allOutputs.filter (!invalid.contains ·))
  let current (drv : String) : Option (Array (String × String)) := do
    let d ← ds.find? (·.drv == drv)
    d.outputs.mapM fun p => (infos.get? p).map (p, ·.narHash)
  -- Rebuild every derivation that is not fixed-output, whose outputs are valid and that has no
  -- observation credited on this host for these bytes. A failed rebuild observed nothing, so it is
  -- tried again.
  let credited := credit host.machine current (← readJournal o.journal)
  let observed (drv : String) : Bool := match credited.get? drv with
    | some o => match o.check with
      | .identical | .different _ => true
      | _ => false
    | none => false
  let pending := ds.filter fun d => !d.fixed && !observed d.drv && (current d.drv).isSome
  let pending := match o.maxChecks with
    | some n => pending.extract 0 n
    | none => pending
  let counter ← IO.mkRef 0
  let invocation ← invocationName
  let tasks ← (List.range o.jobs).toArray.mapM fun i => do
    let mine := (pending.zipIdx.filter (·.2 % o.jobs == i)).map (·.1)
    let handle ← openJournal o.journal invocation i
    IO.asTask (prio := .dedicated) (worker handle host.machine mine o.cores pending.size counter)
  let mut fresh := #[]
  for t in tasks do fresh := fresh ++ (← IO.ofExcept (← IO.wait t))
  let credited := credit host.machine current (credited.toArray.map (·.2) ++ fresh)
  let derivations := ds.map fun d =>
    let obs := if d.fixed then none else credited.get? d.drv
    ({ drv := d.drv, fixed := d.fixed
       outputs := d.outputs.map fun p => (p, (infos.get? p).map (·.narHash))
       check := (obs.map (·.check)).getD .notRun, checked := obs.map (·.checked) } : Entry)
  let sourcePaths := sourcesOf ds
  let sourceInfos ← pathInfos sourcePaths
  let sources := sourcePaths.map fun p => (p, (sourceInfos.get? p).get!.narHash)
  let mut binaries := #[]
  for p in sorted (ds.filter (·.fixed) |>.flatMap (·.outputs) |>.filter (!invalid.contains ·)) ++ sourcePaths do
    let n ← binaryCount p
    if n > 0 then binaries := binaries.push (p, n)
  -- The same build with the release archive's Lean, from this commit.
  let cachedPackage ← nixEval e.flake s!"packages.{o.system}.concrete"
  let cachedCheck ← nixEval e.flake s!"checks.{o.system}.native-tool-policy"
  realise #[cachedPackage, cachedCheck] o.jobs o.cores
  let cachedOuts ← outPaths cachedPackage
  let cachedOut := (cachedOuts.find? (!·.endsWith "-fixtures")).map FilePath.mk
  let cachedFixtures := (cachedOuts.find? (·.endsWith "-fixtures")).map FilePath.mk
  let cachedCheckOut := ((← outPaths cachedCheck)[0]?).map FilePath.mk
  let toolchainOut := ((← outPaths e.toolchain)[0]?).map FilePath.mk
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
  let images ← corpus repoDir o.system
  let work := o.journal / "corpus"
  let mut goldens := #[]
  for program in e.programs do
    let source := repoDir / "tests/slice0" / (program ++ ".con")
    let side (pkg : Option FilePath) : IO (Option CliRun) := match pkg with
      | some p => do
        if ← (p / "bin/concrete").pathExists then some <$> cliBuild (p / "bin/concrete") source (work / program)
        else pure none
      | none => pure none
    let c ← side cachedOut
    let f ← side (← fs "concrete")
    let facts (r : Option CliRun) : Array (String × String) := match r with
      | some r => #[("exit", toString r.status), ("stdout", r.stdout), ("stderr", r.stderr)] ++
          r.files.map fun (n, d) => ("out/" ++ n, d)
      | none => #[]
    artifacts := artifacts ++ pairTrees s!"corpus/{program}" (facts c) (facts f)
    -- The CLI builds the checked route only; the unchecked-route programs' images are compared with
    -- the committed ones by the policy check, and their refusals above.
    unless checkedRoutePrograms.contains program do continue
    for (p, backend, image) in images do
      unless p == program do continue
      let built (r : Option CliRun) := r.bind fun r => (r.files.find? (·.1 == backend ++ ".exe")).map (·.2)
      goldens := goldens.push {
        image := s!"{o.system}/{program}-{backend}.exe", golden := (← digest image)
        cached := built c, fromSource := built f }
  let finished ← utcNow
  let r : Record := {
    repo := e.repo, tree := e.tree, system := o.system, host, started, finished
    toolchain := e.toolchain, seed := seedOf ds infos, binaries, derivations, sources, substituted
    artifacts, goldens }
  IO.FS.writeFile o.out r.text
  let gaps := e.gaps r
  let inventory := e.inventoryFindings r
  for s in r.seed do IO.println s!"seed: {s.path} {s.narHash}"
  for (p, n) in r.binaries do IO.println s!"binary input: {p} ({n} files)"
  for g in gaps do IO.println s!"GAP: {g}"
  for f in r.findings ++ inventory do IO.println s!"FINDING: {f}"
  for i in r.incomplete do IO.println s!"INCOMPLETE: {i}"
  IO.println s!"record {o.out}: {gaps.size} gaps, {r.findings.size + inventory.size} findings, {r.incomplete.size} incomplete"
  return if !gaps.isEmpty then 3 else if !r.incomplete.isEmpty then 2
    else if !(r.findings ++ inventory).isEmpty then 1 else 0

/-! ## Controls -/

private def mutate (j : Json) (key : String) (f : Json → Json) : Json :=
  match j with
  | .obj kvs => match kvs.get? key with
    | some v => .obj (kvs.insert key (f v))
    | none => j
  | _ => j

private def refusedWith {α : Type} (what : String) (result : Except String α) (diagnostic : String) : IO Unit :=
  match result with
  | .ok _ => throw (IO.userError s!"control: {what} was accepted")
  | .error e => ensure (has e diagnostic) s!"control: {what} refused with '{e}', expected '{diagnostic}'"

/-- The substituter probe: `toolchainControls.substituter-probe` is a derivation the binary cache
serves. With it absent from the store, `realise` (the one `record` uses) must build it here: no
signature, registered as built locally. With substituters enabled the cache would supply it,
signed by the cache, and this fails. -/
private def substituterControl (flake system : String) : IO Unit := do
  let drv ← nixEval flake s!"legacyPackages.{system}.toolchainControls.substituter-probe"
  let outs ← outPaths drv
  if (← invalidPaths outs).size != outs.size then
    let del ← run "nix-store" (#["--delete"] ++ outs)
    ensure (del.exitCode == 0)
      s!"control: cannot remove the substituter probe {outs} from the store first: {del.stderr}"
  ensure ((← invalidPaths outs).size == outs.size) s!"control: the substituter probe {outs} is still valid"
  realise #[drv] 1 4
  let infos ← pathInfos outs
  for p in outs do
    let i := (infos.get? p).get!
    ensure (i.builtLocally && i.signers.isEmpty)
      s!"control: the substituter probe {p} was not built here (signers {i.signers}, built locally {i.builtLocally})"
  IO.println s!"substituter probe built here with substituters disabled: {outs}"

/-- The journal controls, on real observations: crediting needs this host and these bytes, and an
interrupted write is never extended. -/
private def journalControl (host : String) (journal : FilePath)
    (current : String → Option (Array (String × String))) : IO Unit := do
  let observations ← readJournal journal
  let credited := credit host current observations
  let some (_, o) := credited.toList.find? (·.2.check == .identical)
    | throw (IO.userError "control: the journal credits no identical rebuild on this host")
  let solo := credit host current #[o]
  ensure (solo.contains o.drv) "control: a credited observation alone is not credited"
  -- A journal copied from another machine.
  let copied := { o with host := o.host ++ "-copied" }
  ensure (!(credit host current #[copied]).contains o.drv)
    "control: an observation from another host was credited"
  -- The output was collected and came back with other bytes: the observation names the old hash.
  let (p, _) := o.narHashes[0]!
  let restored := { o with narHashes := o.narHashes.map fun (q, h) =>
    if q == p then (q, "sha256-" ++ String.ofList (List.replicate 43 'A') ++ "=") else (q, h) }
  ensure (!(credit host current #[restored]).contains o.drv)
    "control: an observation of other bytes was credited"
  -- An interrupted write, then a resumed invocation.
  let dir := journal / "control-interrupted"
  if ← dir.pathExists then IO.FS.removeDirAll dir
  let first ← openJournal dir "first" 0
  first.putStrLn o.encode.compress
  first.putStr ((o.encode.compress).take 20).toString
  first.flush
  ensure ((← readJournal dir) == #[o]) "control: an interrupted final line was not dropped"
  let second ← openJournal dir "second" 0
  second.putStrLn o.encode.compress
  second.flush
  ensure ((← readJournal dir) == #[o, o]) "control: a resumed journal does not read back"
  IO.FS.removeDirAll dir
  IO.println "journal controls passed"

/-- The planted-nondeterminism control and the record controls. `recordPath` is a record this tool
wrote at the checked-out tree, `journal` its journal; every record control alters that real
record. -/
def control (system recordPath : String) (journal : FilePath) : IO UInt32 := do
  let e ← Expected.load system
  let host ← hostFacts
  -- 1. Substituters disabled.
  substituterControl e.flake system
  -- 2. The plant: the overlay's musl writes random bytes. Its unplanted musl is the policy's sysroot.
  let muslDrv ← nixEval e.flake s!"legacyPackages.{system}.toolchainControls.musl"
  let plantedDrv ← nixEval e.flake s!"legacyPackages.{system}.toolchainControls.planted-musl"
  let some musl := e.closure.find? (·.drv == muslDrv)
    | throw (IO.userError s!"the control's musl {muslDrv} is not in the toolchain closure")
  ensure (plantedDrv != muslDrv) "the overlay did not change musl"
  realise #[muslDrv, plantedDrv] 1 4
  let planted ← withOutputs ⟨plantedDrv, "", false, #[], #[], #[]⟩
  let unplantedResult ← checkDerivation musl 4
  ensure (unplantedResult == .identical) s!"control: the unplanted musl rebuild was {unplantedResult.label}"
  let plantedResult ← checkDerivation planted 4
  let .different rebuilt := plantedResult
    | throw (IO.userError s!"control: the planted nondeterminism was not detected ({plantedResult.label})")
  IO.println s!"planted nondeterminism detected: {rebuilt.toList}"
  -- 3. The real record and journal.
  let text ← IO.FS.readFile recordPath
  let r ← IO.ofExcept (Record.parse text)
  ensure (e.gaps r).isEmpty s!"control: the record does not cover the checkout: {e.gaps r}"
  let current (drv : String) : Option (Array (String × String)) := do
    let d ← r.derivations.find? (·.drv == drv)
    d.outputs.mapM fun (p, h) => h.map (p, ·)
  journalControl host.machine journal current
  -- The planted difference, as a record entry, is a finding of a record that still decodes.
  let plantedOutputs ← pathInfos planted.outputs
  let withPlant := { r with derivations := r.derivations.push {
    drv := plantedDrv, fixed := false, outputs := planted.outputs.map fun p => (p, (plantedOutputs.get? p).map PathInfo.narHash)
    check := plantedResult, checked := some (← utcNow) } }
  let reread ← IO.ofExcept (Record.parse withPlant.text)
  ensure (reread.findings.size == r.findings.size + rebuilt.size &&
      rebuilt.all fun (p, h) => reread.findings.any fun f => has f p && has f h)
    s!"control: the planted difference is not a finding of the record: {reread.findings}"
  -- Decoder controls.
  let j ← IO.ofExcept (Json.parse text)
  let parse (j : Json) := Record.parse (j.pretty ++ "\n")
  refusedWith "another version" (parse (mutate j "version" fun _ => toJson (recordVersion + 1)))
    "unsupported toolchain record version"
  refusedWith "another format" (parse (mutate j "format" fun _ => "concrete-toolchain-recorc"))
    "not a toolchain record"
  refusedWith "an extra field" (parse (match j with | .obj kvs => .obj (kvs.insert "extra" Json.null) | _ => j))
    "expected fields"
  refusedWith "a duplicate derivation" (parse (mutate j "derivations" fun
      | .arr ds => .arr (ds.push ds[0]!)
      | v => v)) "duplicate derivation"
  refusedWith "a dropped finding" (parse (mutate j "findings" fun _ => toJson #["planted"]))
    "stored findings differ"
  refusedWith "a bogus store path" (parse (mutate j "toolchain" fun _ => "/nix/store/not-a-store-path.drv"))
    "toolchain is not a derivation"
  -- A duplicate key: the parser keeps one value, so only the canonical-encoding check sees it.
  let versionLine := s!"\"version\": {recordVersion}"
  ensure (has text versionLine) "control: the record has no version line"
  refusedWith "a duplicate version key"
    (Record.parse (text.replace versionLine s!"\"version\": {recordVersion + 1},\n \"version\": {recordVersion}"))
    "not the canonical encoding"
  -- Coverage controls, through `qualifyPair` (the route of `compare`), each with a second host.
  let other := { r with host := { r.host with machine := (hexDigest "other host".toUTF8).get! } }
  let base ← IO.ofExcept (qualifyPair e text other.text)
  let emptied (version : Nat) : String :=
    let j := mutate j "version" fun _ => toJson version
    let j := ["seed", "derivations", "artifacts", "goldens", "findings", "incomplete", "substituted"].foldl
      (fun j k => mutate j k fun _ => Json.arr #[]) j
    let j := ["binaries", "sources"].foldl (fun j k => mutate j k fun _ => Json.mkObj []) j
    let j := mutate j "toolchain" fun _ => "/nix/store/00000000000000000000000000000000-bogus.drv"
    j.pretty ++ "\n"
  let emptiedOther (version : Nat) : String :=
    let k := Json.parse (emptied version) |>.toOption |>.get!
    (mutate k "host" fun h => mutate h "machine" fun _ => toJson other.host.machine).pretty ++ "\n"
  -- Codex's probe: two version-1 records with empty arrays and a bogus toolchain.
  refusedWith "two version-1 records with empty arrays" (qualifyPair e (emptied 1) (emptiedOther 1))
    "unsupported toolchain record version 1"
  refusedWith "two current-version records with empty arrays"
    (qualifyPair e (emptied recordVersion) (emptiedOther recordVersion)) "do not cover the checkout"
  let some victim := r.derivations.find? (!·.fixed)
    | throw (IO.userError "control: the record has no rebuilt derivation")
  let dropped := { other with derivations := other.derivations.filter (·.drv != victim.drv) }
  refusedWith "a record missing one derivation of the closure" (qualifyPair e text dropped.text)
    s!"derivation of the closure not recorded: {victim.drv}"
  let noSource := { other with sources := other.sources.pop }
  refusedWith "a record missing one plain input" (qualifyPair e text noSource.text)
    "recorded plain inputs differ"
  let noGolden := { other with goldens := other.goldens.pop }
  refusedWith "a record missing one committed image" (qualifyPair e text noGolden.text)
    "committed checked-route images"
  let otherTree := { other with tree := String.ofList (List.replicate 40 'a') }
  refusedWith "a record of another tree" (qualifyPair e text otherTree.text) "checkout tree"
  -- Comparison controls.
  refusedWith "a record compared with itself" (qualifyPair e text text) "same host"
  let some (path, some hash) := (r.derivations.find? (fun d => d.outputs.all (·.2.isSome))).map (·.outputs[0]!)
    | throw (IO.userError "control: the record has no valid output")
  let plantedHash := "sha256-" ++ String.ofList (List.replicate 43 'B') ++ "="
  let changed := { other with derivations := other.derivations.map fun (d : Entry) =>
    { d with outputs := d.outputs.map fun (p, h) => if p == path then (p, some plantedHash) else (p, h) } }
  let found ← IO.ofExcept (qualifyPair e text changed.text)
  let extra := found.filter (!base.contains ·)
  ensure (extra.any (· == s!"NAR hash differs across hosts: {path}: {hash} vs {plantedHash}"))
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
  let journalOf (out : String) := FilePath.mk out |>.withExtension "journal"
  match args with
  | "record" :: system :: out :: rest =>
    let o ← IO.ofExcept (parseOptions rest { system, out, journal := journalOf out })
    record o
  | ["compare", system, a, b] =>
    let e ← Expected.load system
    match qualifyPair e (← IO.FS.readFile a) (← IO.FS.readFile b) with
    | .error refusal =>
      IO.println s!"REFUSED: {refusal}"
      return 3
    | .ok found =>
      for f in found do IO.println s!"FINDING: {f}"
      IO.println s!"{system} at tree {e.tree}: {found.size} findings across the two hosts"
      return if found.isEmpty then 0 else 1
  | "control" :: system :: recordPath :: rest =>
    let journal := match rest with
      | ["--journal", d] => some (FilePath.mk d)
      | [] => some (journalOf recordPath)
      | _ => none
    let some journal := journal | IO.eprintln "control: unknown options"; return 3
    control system recordPath journal
  | _ =>
    IO.eprintln "usage: qualify-toolchain record SYSTEM RECORD.json [--jobs N] [--cores N] [--max-checks N] [--journal DIR]\n       qualify-toolchain compare SYSTEM FIRST.json SECOND.json\n       qualify-toolchain control SYSTEM RECORD.json [--journal DIR]"
    return 3
