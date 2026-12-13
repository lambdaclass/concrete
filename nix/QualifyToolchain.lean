import PolicyHarness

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
   host's identity, the NAR hashes of the outputs it was compared with and the digest of its input
   closure (`inputDigests`: the NAR hash of every output and plain input below the derivation), and
   is credited only on the same host, to the same derivation, while both are unchanged. Every
   derivation equal to its rebuild, inductively from the seed, means the closure equals what a build
   with no binary substituter would produce on this host. Fixed-output derivations (sources, pinned
   by hash) are not rebuilt. The realised closure is rooted in the journal directory, so a
   collection between two invocations does not remove it.
4. Names the bootstrap seed (the outputs of fixed-output derivations some derivation of the closure
   runs as its builder, with every fixed-output input of that derivation) and lists every
   fixed-output output and plain store input that contains an ELF or Mach-O file. Both must equal
   the committed inventory `nix/toolchain-seed.json`.
5. Compares the `concrete` package, its fixtures and the policy check built with Lean from source
   with those built with the release archive's Lean (`packages.<system>.concrete`,
   `checks.<system>.native-tool-policy`), each output by NAR hash and file by file, and builds every
   slice-0 corpus program with both installed CLIs and compares their results with each other and,
   for the checked-route programs the CLI builds, with the committed images.
6. Writes the record: format and version, the commit and its tree, the host, the times, the seed,
   the binary inputs, every derivation and plain input, the committed list of known nondeterministic
   outputs (`nix/toolchain-nondeterminism.json`), every comparison, and the findings and incomplete
   observations derived from them. A difference is a finding, a listed one too; nothing is
   normalised away.

`compare A B` (run in a clean checkout of the recorded tree) refuses a record that does not cover
what that checkout determines (the toolchain derivation, its whole closure and plain inputs, the
seed the closure names, the store path of every compared output, every corpus program and committed
image, the committed nondeterminism list, and the input closure each credited rebuild was bound to),
then compares the two hosts' records: every output's NAR hash, every plain input, the seed and every
compared output and artifact digest. `control` runs the controls: the substituter probe, the planted
nondeterminism through the record's own journal and assembly, the journal's binding, and the record
decoder, coverage and comparison on a real record.
-/

open Lean System Concrete.NativePolicy

namespace Concrete.QualifyToolchain

/-- The record format this tool writes and the only one it reads (fail closed on any other). -/
def recordFormat : String := "concrete-toolchain-record"
def recordVersion : Nat := 3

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

/-! ## Input closure -/

private def sha256Text (s : String) : Option String := hexDigest s.toUTF8

/-- The lines of a derivation's plain inputs and input derivations, each input derivation with its
node digest; `none` when a plain input has no NAR hash or an input's node is `none`. -/
private def inputLines (d : Derivation) (hashOf : String → Option String)
    (node : String → Option String) : Option String := do
  let sources ← d.sources.mapM fun s => return s!"source {s} {← hashOf s}\n"
  let inputs ← d.inputs.mapM fun i => return s!"input {i} {← node i}\n"
  return String.join (sources ++ inputs).toList

private partial def nodeDigest (byDrv : Std.HashMap String Derivation) (hashOf : String → Option String)
    (drv : String) : StateM (Std.HashMap String (Option String)) (Option String) := do
  if let some known := (← get).get? drv then return known
  let result ← match byDrv.get? drv with
    | none => pure none
    | some d => do
      let mut nodes : Std.HashMap String (Option String) := {}
      for i in d.inputs do nodes := nodes.insert i (← nodeDigest byDrv hashOf i)
      let outputs := d.outputs.mapM fun p => return s!"output {p} {← hashOf p}\n"
      pure do
        let inputs ← inputLines d hashOf fun i => (nodes.get? i).join
        sha256Text s!"derivation {drv}\n{inputs}{String.join (← outputs).toList}"
  modify (·.insert drv result)
  return result

/-- The input closure digest of every derivation of `ds` (closed under inputs), from `hashOf`, a
store path's NAR hash (`none` when it is not valid). A derivation's digest is the SHA-256 of its
plain inputs with their NAR hashes and its input derivations with their node digests; a node digest
is the SHA-256 of the derivation's path, those same lines and its outputs with their NAR hashes. So
the digest binds the NAR hash of every output and plain input below the derivation in the build
graph, a superset of what its rebuild's sandbox can read, and `none` means one of them is not valid.
The one definition `record` (crediting), `compare` (coverage) and `control` use. -/
def inputDigests (ds : Array Derivation) (hashOf : String → Option String) :
    Std.HashMap String (Option String) := Id.run do
  let byDrv : Std.HashMap String Derivation := ds.foldl (init := {}) fun m d => m.insert d.drv d
  let nodes := (ds.forM fun d => discard (nodeDigest byDrv hashOf d.drv)).run {} |>.2
  return ds.foldl (init := {}) fun m d =>
    m.insert d.drv (inputLines d hashOf (fun i => (nodes.get? i).join) |>.bind sha256Text)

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

/-- What one rebuild check compared, and against what: the NAR hash of every output of the
derivation (read just before the check) and the digest of its input closure (`inputDigests`). -/
structure Compared where
  narHashes : Array (String × String)
  inputs : String
  deriving Inhabited, BEq

/-- One rebuild check as observed: the derivation, the host that ran it, what it compared, the
result and its time. -/
structure Observation where
  drv : String
  host : String
  compared : Compared
  check : Check
  checked : String
  deriving Inhabited, BEq

private def hashesJson (hs : Array (String × String)) : Json :=
  Json.mkObj (hs.toList.map fun (p, h) => (p, toJson h))

def Observation.encode (o : Observation) : Json :=
  Json.mkObj [("drv", toJson o.drv), ("host", toJson o.host),
    ("narHashes", hashesJson o.compared.narHashes), ("inputs", toJson o.compared.inputs),
    ("check", checkToJson o.check), ("checked", toJson o.checked)]

private def hashesOfJson (j : Json) : Except String (Array (String × String)) := do
  let pairs ← (← j.getObj?).toList.mapM fun (p, h) => do
    let h ← h.getStr?
    require (isStorePath p && isNarHash h) s!"malformed output {p}: {h}"
    return (p, h)
  return pairs.toArray

def Observation.decode (j : Json) : Except String Observation := do
  fields j ["drv", "host", "narHashes", "inputs", "check", "checked"]
  let drv : String ← field j "drv"
  require (isStorePath drv && drv.endsWith ".drv") s!"not a derivation path: {drv}"
  let narHashes ← hashesOfJson (← j.getObjVal? "narHashes")
  require (!narHashes.isEmpty) s!"{drv}: an observation names no output"
  let inputs : String ← field j "inputs"
  require (validDigest inputs) s!"{drv}: the input closure digest is not a SHA-256"
  let check ← checkOfJson (← j.getObjVal? "check")
  require (check != .notRun) s!"{drv}: a journal holds observations, not `not-run`"
  return { drv, host := (← field j "host"), compared := { narHashes, inputs }, check
           checked := (← field j "checked") }

/-- Two results for one derivation: an observed difference outranks an identical rebuild, and any
observation outranks a failure, so a retried failure counts and a difference is never forgotten. -/
private def stronger (a b : Observation) : Observation :=
  match a.check, b.check with
  | .different _, _ => a
  | _, .different _ => b
  | .identical, _ => a
  | _, _ => b

/-- The observations credited on `host`: those it made itself of exactly what the derivation is
now, `current drv` (its outputs' NAR hashes and its input closure digest; `none` when one of them is
not valid). The derivation path already determines the derivations below it; the digest adds the
bytes of their outputs and plain inputs. A journal copied from another machine, an observation of
outputs the store no longer holds (collected, and fetched or built again with other contents), and
a rebuild against an input that has since changed bytes (an input collected and rebuilt
differently) are not credited, so that derivation is checked again. -/
def credit (host : String) (current : String → Option Compared)
    (observations : Array Observation) : Std.HashMap String Observation :=
  observations.foldl (init := {}) fun m o =>
    if o.host == host && current o.drv == some o.compared then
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

/-- Check each derivation of `todo` and journal it. The outputs' NAR hashes are read just before
the check; the input closure digest is `inputs`, computed from the store after realisation, whose
paths the realisation rooted. -/
private def worker (handle : IO.FS.Handle) (host : String) (todo : Array Derivation)
    (inputs : String → Option String) (cores : Nat) (total : Nat) (counter : IO.Ref Nat) :
    IO (Array Observation) := do
  let mut results := #[]
  for d in todo do
    let some narHashes ← currentHashes d
      | IO.eprintln s!"outputs no longer valid, not checked: {d.drv}"
    let some inputs := inputs d.drv
      | IO.eprintln s!"an input is not valid, not checked: {d.drv}"
    let check ← checkDerivation d cores
    let o : Observation := { drv := d.drv, host, compared := { narHashes, inputs }, check
                             checked := ← utcNow }
    handle.putStrLn o.encode.compress
    handle.flush
    let n ← counter.modifyGet fun n => (n + 1, n + 1)
    IO.eprintln s!"[{n}/{total}] {check.label} {d.drv}"
    results := results.push o
  return results

/-- Check `pending` in `jobs` workers, each journaling to its own new file of this invocation. -/
def checkAll (journal : FilePath) (invocation host : String) (pending : Array Derivation)
    (inputs : String → Option String) (jobs cores : Nat) : IO (Array Observation) := do
  let counter ← IO.mkRef 0
  let tasks ← (List.range jobs).toArray.mapM fun i => do
    let mine := (pending.zipIdx.filter (·.2 % jobs == i)).map (·.1)
    let handle ← openJournal journal invocation i
    IO.asTask (prio := .dedicated) (worker handle host mine inputs cores pending.size counter)
  let mut fresh := #[]
  for t in tasks do fresh := fresh ++ (← IO.ofExcept (← IO.wait t))
  return fresh

/-! ## Artifacts -/

private def digest (path : FilePath) : IO String := do
  let (_, some d) ← readWithDigest path false | throw (IO.userError s!"cannot digest {path}")
  return d

/-- `readlink`'s output without the one line feed it appends: the target exactly as written. -/
private def linkTarget (link : FilePath) : IO String := do
  let out ← stdoutOf "readlink" #[link.toString]
  return if out.endsWith "\n" then (out.dropEnd 1).toString else out

/-- A fault planted in `treeDigests` by the collector control only: the relative names it drops.
It drops none anywhere else. The control plants it in the collector itself, so that every caller of
`treeDigests` (the record's collection, and any listing that would reuse it) sees the fault, as a
real regression of the collector would be seen. -/
private initialize collectorFault : IO.Ref (String → Bool) ← IO.mkRef fun _ => false

/-- Every entry of a store output or a build directory, by relative name: a file's SHA-256, a
symbolic link's target as written, or the kind of any other entry, so that a type change is a
difference too. -/
private partial def treeDigests (root : FilePath) (rel : String := "") :
    IO (Array (String × String)) := do
  if (← collectorFault.get) rel then return #[]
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
  | .symlink => return #[(rel, s!"symlink to {← linkTarget here}")]
  | _ => return #[(rel, "special file")]

/-- A value `treeDigests` writes: a SHA-256, a symbolic link with its non-empty target, or the kind
of another entry. -/
def isEntryValue (v : String) : Bool :=
  validDigest v || v == "special file" || (v.startsWith "symlink to " && v.length > "symlink to ".length)

/-- An exit status as `record` writes it: the decimal digits of a 32-bit value, no leading zero. -/
def isExitStatus (v : String) : Bool :=
  match v.toNat? with
  | some n => n < 2 ^ 32 && toString n == v
  | none => false

structure Artifact where
  name : String
  cached : Option String
  fromSource : Option String
  deriving Inhabited, BEq

/-- The artifact name of the entry `rel` of the tree `label`: the tree itself for an output that is
one file (`rel` empty). -/
def entryName (label rel : String) : String := if rel.isEmpty then label else label ++ "/" ++ rel

/-- The entries of two trees by name. -/
private def pairTrees (label : String) (cached fromSource : Array (String × String)) : Array Artifact :=
  let names := sorted (cached.map (·.1) ++ fromSource.map (·.1)).toList.eraseDups.toArray
  names.map fun n =>
    let look (t : Array (String × String)) := (t.find? (·.1 == n)).map (·.2)
    { name := entryName label n
      cached := look cached
      fromSource := look fromSource }

/-- Whether an artifact name belongs to the tree `label`: the tree itself (an output that is one
file) or an entry below it. -/
def underLabel (label name : String) : Bool := name == label || name.startsWith (label ++ "/")

/-- The manifest of one side of a tree: the SHA-256 of its entries in the record, one
`name<TAB>value` line each, in the record's order. -/
def manifestOf (label : String) (side : Artifact → Option String) (artifacts : Array Artifact) :
    Option String :=
  sha256Text (String.join (artifacts.filterMap fun a =>
    if underLabel label a.name then (side a).map (s!"{a.name}\t{·}\n") else none).toList)

/-- One side of a compared tree. `path` is the store output for the package, the fixtures and the
policy check (`none` for a corpus program's CLI results), `narHash` its NAR hash when it is valid,
and `manifest` the manifest of the side's entries when the side exists (`none`: absent). -/
structure Side where
  path : Option String
  narHash : Option String
  manifest : Option String
  deriving Inhabited, BEq

/-- A compared tree: `package`, `fixtures`, `policy-check` or `corpus/<program>`. -/
structure Tree where
  label : String
  cached : Side
  fromSource : Side
  deriving Inhabited, BEq

/-- The labels of the store-output trees, in the record's order. -/
def outputLabels : Array String := #["package", "fixtures", "policy-check"]

/-- The entries every present corpus side has, besides the files its `out` directory holds. -/
def corpusFacts : Array String := #["exit", "stdout", "stderr"]

/-- A committed image's file name `<program>-<backend>.exe`, the program and the backend each a
non-empty run of letters, digits and `_`: the one parser of image names, for `corpus` and
`goldenEntry`. -/
def imageName (file : String) : Option (String × String) := do
  let base ← (file.dropSuffix? ".exe").map (·.toString)
  let [program, backend] := base.splitOn "-" | none
  let word (s : String) := !s.isEmpty && s.all fun c => c.isAlphanum || c == '_'
  guard (word program && word backend)
  return (program, backend)

/-- The corpus entry of the committed image `<system>/<program>-<backend>.exe`: the
`out/<backend>.exe` the CLI built for that program. -/
def goldenEntry (system image : String) : Option String := do
  let rest ← (image.dropPrefix? (system ++ "/")).map (·.toString)
  let (program, backend) ← imageName rest
  return s!"corpus/{program}/out/{backend}.exe"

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

/-! ## Known nondeterminism -/

/-- An output whose rebuild is known to differ, with the cause found by reading the two builds.
Listing it does not qualify it: its difference stays a finding, and the record shows the cause next
to it. -/
structure Nondeterministic where
  drv : String
  output : String
  cause : String
  deriving Inhabited, BEq

def nondeterminismFile : String := "nix/toolchain-nondeterminism.json"

private def nondeterministicOfJson (j : Json) : Except String Nondeterministic := do
  fields j ["drv", "output", "cause"]
  let n : Nondeterministic := { drv := (← field j "drv"), output := (← field j "output"), cause := (← field j "cause") }
  require (isStorePath n.drv && n.drv.endsWith ".drv" && isStorePath n.output && !n.cause.isEmpty)
    s!"malformed nondeterministic output {n.output}"
  return n

private def nondeterministicJson (n : Nondeterministic) : Json :=
  Json.mkObj [("drv", toJson n.drv), ("output", toJson n.output), ("cause", toJson n.cause)]

/-- The committed list of `system` (empty when the file has none for it), each output once. -/
def Nondeterministic.parse (raw : String) (system : String) : Except String (Array Nondeterministic) := do
  let j ← Json.parse raw
  fields j ["format", "version", "systems"]
  require ((← field (α := String) j "format") == "concrete-toolchain-nondeterminism")
    "not a nondeterminism list"
  require ((← field (α := Nat) j "version") == 1) "unsupported nondeterminism list version"
  let systems ← (← j.getObjVal? "systems").getObj?
  let some s := systems.get? system | return #[]
  let list ← (← s.getArr?).mapM nondeterministicOfJson
  require ((list.map (·.output)).toList.eraseDups.length == list.size) "an output listed twice"
  return list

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
  /-- The input closure digest the credited observation was made against. -/
  inputs : Option String
  deriving Inhabited, BEq

structure SeedPath where
  drv : String
  path : String
  /-- `none` when the path is not valid. -/
  narHash : Option String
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
  /-- The checkout's list of known nondeterministic outputs, `nondeterminismFile`. -/
  nondeterminism : Array Nondeterministic
  /-- Outputs this run's realisation added that are not registered as built here. -/
  substituted : Array String
  trees : Array Tree
  artifacts : Array Artifact
  goldens : Array Golden
  deriving Inhabited

private def absent : Option String → String
  | some d => d
  | none => "absent"

/-- The NAR hash a record gives each store path it names: its derivations' outputs (`none` when not
valid) and its plain inputs. The decoder refuses a record that gives one path two hashes. -/
def Record.hashes (r : Record) : Std.HashMap String (Option String) :=
  let outputs := r.derivations.foldl (init := {}) fun m e =>
    e.outputs.foldl (init := m) fun m (p, h) => m.insert p h
  r.sources.foldl (init := outputs) fun m (p, h) => m.insert p (some h)

private def sideText (s : Side) : String :=
  match s.manifest with
  | none => "absent"
  | some m => (match s.narHash with | some n => s!"NAR {n}, " | none => "") ++ s!"entries {m}"

/-- The differences a record shows. Derived from its contents, never stored independently. A
difference of an output the nondeterminism list names is a finding with its listed cause, and a
listed output whose rebuild is not recorded as differing is a finding too, so the list stays exact. -/
def Record.findings (r : Record) : Array String := Id.run do
  let mut out := #[]
  for e in r.derivations do
    if let .different rebuilt := e.check then
      for (path, h) in rebuilt do
        let stored := ((e.outputs.find? (·.1 == path)).bind (·.2)).getD "unknown"
        let cause := match r.nondeterminism.find? (·.output == path) with
          | some n => s!"; listed in {nondeterminismFile}, not fixed: {n.cause}"
          | none => ""
        out := out.push s!"rebuild differs from the stored output: {path} ({e.drv}): stored {stored}, rebuilt {h}{cause}"
  for n in r.nondeterminism do
    let differs := r.derivations.any fun e => e.drv == n.drv && match e.check with
      | .different rebuilt => rebuilt.any (·.1 == n.output)
      | _ => false
    unless differs do
      out := out.push s!"{nondeterminismFile} lists {n.output} ({n.drv}), whose rebuild this record does not show differing"
  for p in r.substituted do
    out := out.push s!"realised with substituters disabled but not registered as built here: {p}"
  for t in r.trees do
    unless t.cached.narHash == t.fromSource.narHash && t.cached.manifest == t.fromSource.manifest &&
        t.cached.manifest.isSome do
      out := out.push s!"cached-toolchain and from-source {t.label} differ: {sideText t.cached} vs {sideText t.fromSource}"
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

private def sideJson (s : Side) : Json :=
  Json.mkObj [("path", optJson s.path), ("narHash", optJson s.narHash), ("manifest", optJson s.manifest)]

def Record.encode (r : Record) : Json :=
  Json.mkObj [
    ("format", toJson recordFormat), ("version", toJson recordVersion), ("repo", toJson r.repo),
    ("tree", toJson r.tree), ("system", toJson r.system),
    ("host", Json.mkObj [("uname", toJson r.host.uname), ("cpu", toJson r.host.cpu),
      ("nix", toJson r.host.nix), ("machine", toJson r.host.machine)]),
    ("started", toJson r.started), ("finished", toJson r.finished), ("toolchain", toJson r.toolchain),
    ("seed", Json.arr (r.seed.map fun s =>
      Json.mkObj [("drv", toJson s.drv), ("path", toJson s.path), ("narHash", optJson s.narHash)])),
    ("binaries", Json.mkObj (r.binaries.toList.map fun (p, n) => (p, toJson n))),
    ("derivations", Json.arr (r.derivations.map fun e =>
      Json.mkObj [("drv", toJson e.drv), ("fixedOutput", toJson e.fixed),
        ("outputs", Json.mkObj (e.outputs.toList.map fun (p, h) => (p, optJson h))),
        ("check", checkToJson e.check), ("checked", optJson e.checked), ("inputs", optJson e.inputs)])),
    ("sources", hashesJson r.sources),
    ("nondeterminism", Json.arr (r.nondeterminism.map nondeterministicJson)),
    ("substituted", toJson r.substituted),
    ("trees", Json.arr (r.trees.map fun (t : Tree) =>
      Json.mkObj [("label", toJson t.label), ("cached", sideJson t.cached),
        ("fromSource", sideJson t.fromSource)])),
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

private def sideOfJson (j : Json) : Except String Side := do
  fields j ["path", "narHash", "manifest"]
  let s : Side := { path := (← optField j "path"), narHash := (← optField j "narHash")
                    manifest := (← optField j "manifest") }
  require (s.path.all isStorePath && s.narHash.all isNarHash && s.manifest.all validDigest)
    s!"malformed side {absent s.path}"
  return s

/-- The sides of a tree and of its artifacts, by name. -/
def sides : Array (String × (Tree → Side) × (Artifact → Option String)) :=
  #[("cached", Tree.cached, Artifact.cached), ("fromSource", Tree.fromSource, Artifact.fromSource)]

/-- What a record must hold together, whatever checkout it is compared in: one NAR hash per store
path; each seed entry an output of its fixed-output derivation with that output's hash; each binary
input a fixed-output output or a plain input; every artifact in exactly one tree, with a value of
its kind and no empty one; each tree side's manifest equal to its entries'; a store-output side
valid exactly when its entries exist, with the closure's NAR hash for a path of the closure; a
corpus side present exactly when that side's package has `bin/concrete`, with its exit status and
the SHA-256 digests of its stdout and stderr; and each committed-image comparison's built digests
those of the image's corpus entry (`goldenEntry`). Which entries a tree holds is not decided here:
`Record.listed` compares them with what the comparing host lists itself. -/
private def Record.wellFormed (r : Record) : Except String Unit := do
  let mut hashes : Std.HashMap String (Option String) := {}
  for e in r.derivations do
    for (p, h) in e.outputs do
      if let some prior := hashes.get? p then
        require (prior == h) s!"{p} is given two NAR hashes: {absent prior} and {absent h}"
      hashes := hashes.insert p h
  for (p, h) in r.sources do
    require (!hashes.contains p) s!"{p} is both an output and a plain input"
    hashes := hashes.insert p (some h)
  for s in r.seed do
    let producer := r.derivations.find? (·.drv == s.drv)
    require (producer.any fun e => e.fixed && e.outputs.contains (s.path, s.narHash))
      s!"seed entry {s.path}: not an output of the fixed-output derivation {s.drv} with NAR hash {absent s.narHash}"
  for (p, n) in r.binaries do
    require (n > 0 && (r.sources.any (·.1 == p) ||
        r.derivations.any fun e => e.fixed && e.outputs.any (·.1 == p)))
      s!"binary input {p}: not a fixed-output output or plain input with binary files"
  unique (r.trees.map (·.label)) "tree"
  for a in r.artifacts do
    let owners := r.trees.filter (underLabel ·.label a.name)
    let some t := owners[0]? | throw s!"artifact {a.name} belongs to no tree"
    require (owners.size == 1) s!"artifact {a.name} belongs to {owners.size} trees"
    let corpus := t.label.startsWith "corpus/"
    let rel := (a.name.drop (t.label.length + 1)).toString
    require (!corpus || corpusFacts.contains rel || rel.startsWith "out/")
      s!"artifact {a.name} is not a CLI result"
    -- The exit status is a number and the output streams are SHA-256 digests (`cliBuild`); every
    -- other entry is a `treeDigests` value.
    let valid (v : String) :=
      if corpus && rel == "exit" then isExitStatus v
      else if corpus && (rel == "stdout" || rel == "stderr") then validDigest v
      else isEntryValue v
    require (a.cached.all valid && a.fromSource.all valid) s!"artifact {a.name}: malformed value"
  let cli (side : Artifact → Option String) :=
    r.artifacts.any fun a => a.name == "package/bin/concrete" && (side a).isSome
  for t in r.trees do
    let corpus := t.label.startsWith "corpus/"
    for (name, side, entry) in sides do
      let s := side t
      match s.manifest with
      | some m =>
        require (manifestOf t.label entry r.artifacts == some m)
          s!"{t.label}: the {name} manifest is not its entries' (an entry dropped or changed)"
      | none =>
        require (!r.artifacts.any fun a => underLabel t.label a.name && (entry a).isSome)
          s!"{t.label}: entries of an absent {name} side"
      match s.path with
      | some p =>
        require (!corpus) s!"{t.label}: a corpus program's results are not a store output"
        require (s.narHash.isSome == s.manifest.isSome) s!"{t.label}: the {name} output is valid exactly when it has entries"
        if let some h := hashes.get? p then
          require (h == s.narHash) s!"{t.label}: the {name} output {p} has NAR hash {absent h} in the closure, {absent s.narHash} here"
      | none =>
        require (corpus && s.narHash.isNone) s!"{t.label}: the {name} side names no store output"
        require (s.manifest.isSome == cli entry)
          s!"{t.label}: the {name} results exist exactly when that package has bin/concrete"
        if s.manifest.isSome then
          for f in corpusFacts do
            require (r.artifacts.any fun a => a.name == s!"{t.label}/{f}" && (entry a).isSome)
              s!"{t.label}: no {name} {f}"
  for g in r.goldens do
    let some entry := goldenEntry r.system g.image | throw s!"{g.image}: not an image of {r.system}"
    let found := r.artifacts.find? (·.name == entry)
    for (name, _, side) in sides do
      require (found.bind side == if name == "cached" then g.cached else g.fromSource)
        s!"{g.image}: the {name} image digest is not {entry}'s"

/-- Strict decoding: the exact fields, this format and version, well-formed store paths, hashes and
commits, no duplicates, a fixed-output derivation never checked and a checked one with its time and
input closure digest, a well-formed whole (`Record.wellFormed`), and stored findings and incomplete
observations equal to the ones the contents imply. -/
def Record.decode (j : Json) : Except String Record := do
  fields j ["format", "version", "repo", "tree", "system", "host", "started", "finished", "toolchain",
    "seed", "binaries", "derivations", "sources", "nondeterminism", "substituted", "trees",
    "artifacts", "goldens", "findings", "incomplete"]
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
    let entry : SeedPath := { drv := (← field s "drv"), path := (← field s "path"), narHash := (← optField s "narHash") }
    require (isStorePath entry.drv && isStorePath entry.path && entry.narHash.all isNarHash)
      s!"malformed seed entry {entry.path}"
    return entry
  unique (seed.map (·.path)) "seed path"
  let binaries ← (← (← j.getObjVal? "binaries").getObj?).toList.toArray.mapM fun (p, n) => do
    require (isStorePath p) s!"malformed binary input {p}"
    return (p, ← n.getNat?)
  let derivations ← (← field (α := Array Json) j "derivations").mapM fun e => do
    fields e ["drv", "fixedOutput", "outputs", "check", "checked", "inputs"]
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
    let inputs ← optField e "inputs"
    require (!fixed || check == .notRun) s!"{drv}: a fixed-output derivation is never rebuilt"
    require ((check == .notRun) == checked.isNone && checked.isNone == inputs.isNone)
      s!"{drv}: a check result, its time and its input closure digest go together"
    require (inputs.all validDigest) s!"{drv}: the input closure digest is not a SHA-256"
    return ({ drv, fixed, outputs, check, checked, inputs } : Entry)
  unique (derivations.map (·.drv)) "derivation"
  let sources ← hashesOfJson (← j.getObjVal? "sources")
  let nondeterminism ← (← field (α := Array Json) j "nondeterminism").mapM nondeterministicOfJson
  unique (nondeterminism.map (·.output)) "nondeterministic output"
  let substituted : Array String ← field j "substituted"
  require (substituted.all isStorePath) "malformed substituted path"
  let trees ← (← field (α := Array Json) j "trees").mapM fun t => do
    fields t ["label", "cached", "fromSource"]
    let label : String ← field t "label"
    return ({ label, cached := ← sideOfJson (← t.getObjVal? "cached")
              fromSource := ← sideOfJson (← t.getObjVal? "fromSource") } : Tree)
  let artifacts ← (← field (α := Array Json) j "artifacts").mapM fun a => do
    fields a ["name", "cached", "fromSource"]
    return ({
      name := (← field a "name"), cached := (← optField a "cached")
      fromSource := (← optField a "fromSource") } : Artifact)
  unique (artifacts.map (·.name)) "artifact"
  let goldens ← (← field (α := Array Json) j "goldens").mapM fun g => do
    fields g ["image", "golden", "cached", "fromSource"]
    let golden : Golden := {
      image := (← field g "image"), golden := (← field g "golden")
      cached := (← optField g "cached"), fromSource := (← optField g "fromSource") }
    require (validDigest golden.golden && golden.cached.all validDigest && golden.fromSource.all validDigest)
      s!"{golden.image}: malformed image digest"
    return golden
  unique (goldens.map (·.image)) "golden image"
  let r : Record := {
    repo, tree, system := (← field j "system"), host, started := (← field j "started")
    finished := (← field j "finished"), toolchain, seed, binaries, derivations, sources
    nondeterminism, substituted, trees, artifacts, goldens }
  r.wellFormed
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

/-- The seed paths of a closure, as (fixed-output derivation, output): the outputs of fixed-output
derivations some derivation of the closure runs as its builder, and every fixed-output input of
such a derivation. Derived from the graph. -/
def seedPaths (ds : Array Derivation) : Array (String × String) := Id.run do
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
  return unique.flatMap fun drv => (((byDrv.get? drv).map (·.outputs)).getD #[]).map (drv, ·)

/-! ## What a checkout determines -/

/-- Everything a record of `system` must cover, determined by the checked-out tree. -/
structure Expected where
  repo : String
  tree : String
  system : String
  flake : String
  toolchain : String
  closure : Array Derivation
  /-- The compared store outputs, as (label, cached-toolchain path, from-source path), in
  `outputLabels` order: the evaluation's output paths. -/
  outputs : Array (String × String × String)
  /-- Corpus programs with the committed images of the ones the CLI builds (checked route). -/
  programs : Array String
  goldens : Array (String × String)
  inventory : Option Inventory
  nondeterminism : Array Nondeterministic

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
  let seed := sorted ((seedPaths e.closure).map fun (d, p) => s!"{d} {p}")
  unless sorted (r.seed.map fun s => s!"{s.drv} {s.path}") == seed do
    out := out.push s!"recorded seed {r.seed.map (·.path)}, the closure's {seed}"
  let hashes := r.hashes
  let digests := inputDigests e.closure fun p => (hashes.get? p).join
  for x in r.derivations do
    if let some i := x.inputs then
      let now := (digests.get? x.drv).join
      unless now == some i do
        out := out.push s!"{x.drv}: the credited rebuild was made against input closure {i}, the recorded hashes give {absent now}"
  unless r.nondeterminism == e.nondeterminism do
    out := out.push s!"recorded nondeterminism list differs from the checkout's {nondeterminismFile}"
  let labels := outputLabels ++ e.programs.map ("corpus/" ++ ·)
  unless r.trees.map (·.label) == labels do
    out := out.push s!"recorded trees {r.trees.map (·.label)}, expected {labels}"
  for (label, cached, fromSource) in e.outputs do
    for t in r.trees do
      unless t.label == label do continue
      unless t.cached.path == some cached && t.fromSource.path == some fromSource do
        out := out.push s!"{label}: recorded outputs {absent t.cached.path} and {absent t.fromSource.path}, checkout evaluates {cached} and {fromSource}"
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
  let seedPairs := sorted (r.seed.map fun s => s!"{s.path} {absent s.narHash}").toList.eraseDups.toArray
  let invPairs := sorted (inv.seed.map fun s => s!"{s.path} {s.narHash}")
  unless seedPairs == invPairs do out := out.push s!"seed {seedPairs} differs from the inventory's {invPairs}"
  let hashes := r.hashes
  for (p, n) in r.binaries do
    let nar := (hashes.get? p).join
    match (inv.seed ++ inv.binaryData).find? (·.path == p) with
    | none => out := out.push s!"binary input not in the inventory: {p} ({n} binary files)"
    | some i =>
      unless i.binaries == n && nar == some i.narHash do
        out := out.push s!"binary input {p}: {n} binary files, NAR {absent nar}; inventory {i.binaries}, {i.narHash}"
  for i in inv.seed ++ inv.binaryData do
    unless i.binaries == 0 || r.binaries.any (·.1 == i.path) do
      out := out.push s!"inventory binary input not among the record's binary inputs: {i.path}"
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
  for t in a.trees do
    let u := (b.trees.find? (·.label == t.label)).getD default
    for (side, f, _) in sides do
      unless f t == f u do
        out := out.push s!"{side} {t.label} differs across hosts: {sideText (f t)} vs {sideText (f u)}"
  let names := sorted (a.artifacts.map (·.name) ++ b.artifacts.map (·.name)).toList.eraseDups.toArray
  for n in names do
    let x := a.artifacts.find? (·.name == n)
    let y := b.artifacts.find? (·.name == n)
    for (side, _, f) in sides do
      let dx := x.bind f
      let dy := y.bind f
      unless dx == dy do
        out := out.push s!"{side} artifact differs across hosts: {n}: {absent dx} vs {absent dy}"
  return out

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

private def evalRaw (flake attr : String) : IO String :=
  return trimmed (← stdoutOf "nix" #["eval", "--raw", s!"{flake}#{attr}"])

private def nixEval (flake attr : String) : IO String := evalRaw flake s!"{attr}.drvPath"

/-- The programs the CLI builds: the checked route. `nix/EmitPolicyFixtures.lean` builds `answer`
on the checked route and `trap` on the unchecked one (tests/golden/native_image/README.md). -/
def checkedRoutePrograms : Array String := #["answer"]

/-- Corpus programs: the slice-0 programs the committed images of this system were built from,
each image as (program, backend, path). -/
private def corpus (repo : FilePath) (system : String) : IO (Array (String × String × FilePath)) := do
  let dir := repo / "tests/golden/native_image" / system
  let images := sorted (((← dir.readDir).map (·.fileName)).filter (·.endsWith ".exe"))
  images.mapM fun (image : String) => do
    let some (program, backend) := imageName image
      | throw (IO.userError s!"unexpected committed image name {image}")
    return (program, backend, dir / image)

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
  let nondeterminism ← IO.ofExcept ((Nondeterministic.parse
    (← IO.FS.readFile (repoDir / nondeterminismFile)) system).mapError (s!"{nondeterminismFile}: " ++ ·))
  -- The outputs `toolchain-from-source` links (its passthru) and their release-archive builds.
  let path (attr : String) := evalRaw flake s!"{attr}.outPath"
  let fromSource := s!"packages.{system}.toolchain-from-source"
  let outputs := #[
    ("package", ← path s!"packages.{system}.concrete", ← path s!"{fromSource}.concrete"),
    ("fixtures", ← path s!"packages.{system}.concrete.fixtures", ← path s!"{fromSource}.concrete.fixtures"),
    ("policy-check", ← path s!"checks.{system}.native-tool-policy", ← path s!"{fromSource}.check")]
  ensure (outputs.map (·.1) == outputLabels) "the compared outputs are not `outputLabels`"
  return { repo, tree, system, flake, toolchain, closure := ds, outputs, programs, goldens, inventory
           nondeterminism }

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

structure Options where
  system : String
  out : FilePath
  journal : FilePath
  jobs : Nat := 2
  cores : Nat := 4
  /-- At most this many rebuilds in this invocation; the rest stay `not-run` (incomplete). -/
  maxChecks : Option Nat := none

/-- Build what is missing, with substituters disabled. With `root`, every output is also rooted
there (`nix build --out-link`), so that a collection does not remove what the journal observed. -/
def realise (drvs : Array String) (jobs cores : Nat) (root : Option FilePath := none) : IO Unit := do
  let link := match root with
    | some r => #["--out-link", r.toString]
    | none => #["--no-link"]
  -- Failures are recorded as invalid outputs below, not raised: the record lists them.
  let status ← streamed "nix" (#["build"] ++ link ++ #["--keep-going", "--max-jobs", toString jobs,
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

structure CliRun where
  status : UInt32
  stdout : String
  stderr : String
  files : Array (String × String)

/-- `cli build` of the program `source` in `work`, with the files of its `out` directory as
`collect` lists them: `treeDigests` in `record`, Nix's listing (`narListing`) in
`Expected.observe`. -/
private def cliBuild (cli : FilePath) (source work : FilePath)
    (collect : FilePath → IO (Array (String × String))) : IO CliRun := do
  if ← work.pathExists then IO.FS.removeDirAll work
  IO.FS.createDirAll work
  let name := source.fileName.get!
  IO.FS.writeBinFile (work / name) (← IO.FS.readBinFile source)
  let out ← run cli.toString #["build", name, "-o", "out"] (some work)
  let files ← if ← (work / "out").pathExists then collect (work / "out") else pure #[]
  let some so := hexDigest out.stdout.toUTF8 | throw (IO.userError "digest")
  let some se := hexDigest out.stderr.toUTF8 | throw (IO.userError "digest")
  return ⟨out.exitCode, so, se, files⟩

/-- A CLI run's entries in its program's tree: the exit status, the SHA-256 of standard output and
error, and each file of the `out` directory. The one assembly `record` and `Expected.observe` use. -/
def CliRun.facts (r : CliRun) : Array (String × String) :=
  #[("exit", toString r.status), ("stdout", r.stdout), ("stderr", r.stderr)] ++
    r.files.map fun (n, d) => ("out/" ++ n, d)

/-! ## Nix's listing of a tree

What a tree holds is taken from Nix, not from `treeDigests`: `nix-store --dump` serialises the tree
as a NAR (the bytes whose SHA-256 is its NAR hash), and the reader below, which does not call
`treeDigests` (the two share only the SHA-256), lists the NAR's regular files and symbolic links with the values `treeDigests` writes
for them: a file's SHA-256 of the contents the NAR holds, a link's target. A NAR holds no other kind
of entry. Directories are not entries (as in `treeDigests`), so an empty directory and the
executable bit are not compared here; for a store output both are in the NAR hash, which is
compared, and for a CLI's `out` directory they are not compared. The reader refuses any archive that
is not exactly one NAR as Nix writes it: a length past the end, nonzero padding, an unknown tag, a
name that is empty, `.`, `..`, holds `/` or NUL, or is not UTF-8, a symbolic link target that is
empty, holds NUL or is not UTF-8, names out of strictly ascending order (which excludes duplicates),
or bytes after the root. -/

namespace Nar

/-- The little-endian 64-bit number at `pos` (eight bytes there). -/
private def u64 (b : ByteArray) (pos : Nat) : Nat :=
  (List.range 8).foldr (fun k n => n * 256 + (b.get! (pos + k)).toNat) 0

/-- The NAR string at `pos` (its length, its bytes and zero padding to a multiple of eight) and the
position after it. -/
private def str (b : ByteArray) (pos : Nat) : Except String (ByteArray × Nat) := do
  unless pos + 8 ≤ b.size do throw s!"NAR: no string length at byte {pos}"
  let n := u64 b pos
  let start := pos + 8
  let padded := (n + 7) / 8 * 8
  unless padded ≤ b.size - start do throw s!"NAR: a string of {n} bytes at byte {pos} passes the end"
  for i in [start + n:start + padded] do
    unless b.get! i == 0 do throw s!"NAR: nonzero padding at byte {i}"
  return (b.extract start (start + n), start + padded)

private def text (s : ByteArray) (pos : Nat) : Except String String :=
  match String.fromUTF8? s with
  | some t => pure t
  | none => throw s!"NAR: a string before byte {pos} is not UTF-8"

/-- The tag at `pos`, which must be `expected`, and the position after it. -/
private def tag (b : ByteArray) (pos : Nat) (expected : String) : Except String Nat := do
  let (s, next) ← str b pos
  unless s.data == expected.toUTF8.data do throw s!"NAR: expected '{expected}' at byte {pos}"
  return next

/-- The node at `pos`, named `rel` below the root: its regular files and symbolic links, and the
position after it. Each node takes at least eight bytes, so `fuel` (the archive's size) bounds the
nesting. -/
private def node (b : ByteArray) : Nat → String → Nat → Except String (Array (String × String) × Nat)
  | 0, _, pos => throw s!"NAR: nested too deeply at byte {pos}"
  | fuel + 1, rel, pos => do
    let pos ← tag b pos "("
    let pos ← tag b pos "type"
    let (kind, pos) ← str b pos
    match ← text kind pos with
    | "regular" =>
      let (first, afterFirst) ← str b pos
      let pos ← match ← text first afterFirst with
        | "executable" =>
          let (empty, next) ← str b afterFirst
          unless empty.isEmpty do throw s!"NAR: the executable marker at byte {afterFirst} is not empty"
          tag b next "contents"
        | "contents" => pure afterFirst
        | other => throw s!"NAR: unexpected '{other}' in a regular file at byte {pos}"
      let (contents, pos) ← str b pos
      let some d := hexDigest contents | throw s!"NAR: {rel} is too large to digest"
      return (#[(rel, d)], ← tag b pos ")")
    | "symlink" =>
      let pos ← tag b pos "target"
      let (target, next) ← str b pos
      let target ← text target next
      if target.isEmpty || target.contains (Char.ofNat 0) then
        throw s!"NAR: the symbolic link {rel} has an empty target or one holding NUL"
      return (#[(rel, s!"symlink to {target}")], ← tag b next ")")
    | "directory" =>
      let mut out := #[]
      let mut pos := pos
      let mut last : Option String := none
      -- Each entry takes at least eight bytes, so the archive's size bounds their number.
      for _ in [0:b.size] do
        let (s, next) ← str b pos
        match ← text s next with
        | ")" => return (out, next)
        | "entry" =>
          let p ← tag b next "("
          let p ← tag b p "name"
          let (raw, p) ← str b p
          let name ← text raw p
          if name.isEmpty || name == "." || name == ".." || name.contains '/' || name.contains (Char.ofNat 0) then
            throw s!"NAR: invalid entry name '{name}' at byte {p}"
          if last.any (name ≤ ·) then throw s!"NAR: entry '{name}' at byte {p} is not after '{last.getD ""}'"
          last := some name
          let p ← tag b p "node"
          let (sub, p) ← node b fuel (if rel.isEmpty then name else rel ++ "/" ++ name) p
          out := out ++ sub
          pos ← tag b p ")"
        | other => throw s!"NAR: unexpected '{other}' in a directory at byte {pos}"
      throw s!"NAR: a directory at byte {pos} does not end"
    | other => throw s!"NAR: unknown node type '{other}' at byte {pos}"

/-- The regular files and symbolic links of the NAR `b`, by name below its root (the root itself
is the empty name). -/
def entries (b : ByteArray) : Except String (Array (String × String)) := do
  let pos ← tag b 0 "nix-archive-1"
  let (out, pos) ← node b b.size "" pos
  unless pos == b.size do throw s!"NAR: {b.size - pos} bytes after the root"
  return out

private def base64Char (n : Nat) : Char :=
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/".toList[n % 64]!

/-- Padded base64. -/
private def base64 : List UInt8 → List Char
  | a :: b :: c :: rest =>
    let n := a.toNat * 65536 + b.toNat * 256 + c.toNat
    [base64Char (n / 262144), base64Char (n / 4096), base64Char (n / 64), base64Char n] ++ base64 rest
  | [a, b] =>
    let n := a.toNat * 65536 + b.toNat * 256
    [base64Char (n / 262144), base64Char (n / 4096), base64Char (n / 64), '=']
  | [a] =>
    let n := a.toNat * 65536
    [base64Char (n / 262144), base64Char (n / 4096), '=', '=']
  | [] => []

/-- The NAR hash of the NAR `b` as Nix writes it: `sha256-` and the padded base64 of its SHA-256. -/
def narHash (b : ByteArray) : Option String :=
  (Artifact.Sha256.hashStreaming b).map fun d => "sha256-" ++ String.ofList (base64 d.data.toList)

end Nar

/-- `nix-store --dump` of `path`: the NAR Nix serialises it as. -/
private def narDump (path : FilePath) : IO ByteArray := do
  let child ← IO.Process.spawn
    { cmd := "nix-store", args := #["--dump", path.toString], stdin := .null, stdout := .piped, stderr := .inherit }
  let bytes ← child.stdout.readBinToEnd
  let status ← child.wait
  ensure (status == 0) s!"nix-store --dump {path} exited {status}"
  return bytes

/-- Nix's listing of the tree at `path`: the NAR hash of the NAR `nix-store --dump` writes, and its
files and symbolic links as `Nar.entries` reads them from those same bytes. -/
def narListing (path : FilePath) : IO (String × Array (String × String)) := do
  let nar ← narDump path
  let some h := Nar.narHash nar | throw (IO.userError s!"the NAR of {path} is too large to digest")
  let entries ← IO.ofExcept ((Nar.entries nar).mapError (s!"{path}: " ++ ·))
  return (h, entries)

/-! ## What this host lists itself

A record's entries are what its host's collection (`treeDigests`) wrote, and its manifests are
computed from them, so a collection that drops a file writes a record that agrees with itself, and a
listing taken by the same collector would agree with it too. What a tree must hold comes from Nix
instead: the comparing host takes each compared store output it holds from the store path itself
(`narListing`, whose NAR hash must be the recorded one), and runs that package's `concrete` on the
corpus, listing each `out` directory the same way. -/

/-- A compared store output this host holds: the NAR hash of the NAR Nix writes for it here (not
read from the store's database), its entries as that NAR lists them, and, for a package with
`bin/concrete`, that CLI's corpus results here, by program. -/
structure Held where
  path : String
  narHash : String
  entries : Array (String × String)
  corpus : Array (String × Array (String × String))

/-- What this host lists itself, by Nix's listing (`narListing`, never `treeDigests`): the compared
store outputs the checkout determines that are valid in this host's store, with the corpus run in
`work`. -/
def Expected.observe (e : Expected) (work : FilePath) : IO (Array Held) := do
  let repoDir ← IO.currentDir
  let paths := (e.outputs.flatMap fun (_, c, f) => #[c, f]).toList.eraseDups.toArray
  let packages := (e.outputs.filter (·.1 == "package")).flatMap fun (_, c, f) => #[c, f]
  let invalid ← invalidPaths paths
  (paths.filter (!invalid.contains ·)).mapM fun (p : String) => do
    let (narHash, entries) ← narListing (FilePath.mk p)
    let corpus : Array (String × Array (String × String)) ←
      if packages.contains p && entries.any (·.1 == "bin/concrete") then
        e.programs.mapM fun (program : String) => do
          let source := repoDir / "tests/slice0" / (program ++ ".con")
          let run ← cliBuild (FilePath.mk p / "bin/concrete") source (work / program) fun d => (·.2) <$> narListing d
          return (program, run.facts)
      else pure #[]
    return { path := p, narHash, entries, corpus }

/-- Each tree side of `r` against what this host holds (`held`). A store-output side, or a corpus
side whose package side, has a recorded NAR hash this host holds that path with: its entries must
be exactly the ones listed here (the output's files, or that CLI's results; none when the package
has no `bin/concrete`), and any other set refuses the record (the first array). A side this host
does not hold with that NAR hash is not listed here: a finding (the second array), never a pass. A
side without a NAR hash has no entries (`Record.wellFormed`) and is already a finding. -/
def Record.listed (r : Record) (held : Array Held) : Array String × Array String := Id.run do
  let mut refusals := #[]
  let mut unlisted := #[]
  let package := (r.trees.find? (·.label == "package")).getD default
  for t in r.trees do
    let program := (t.label.dropPrefix? "corpus/").map (·.toString)
    for (name, side, entry) in sides do
      let store := side (if program.isSome then package else t)
      let some p := store.path | continue
      let some h := store.narHash | continue
      let some x := held.find? (·.path == p)
        | unlisted := unlisted.push s!"{t.label}: the {name} side is not listed here: {p} is not valid in this store"; continue
      unless x.narHash == h do
        unlisted := unlisted.push s!"{t.label}: the {name} side is not listed here: this store's {p} has NAR hash {x.narHash}, the record {h}"
        continue
      let (source, listed) : String × Array (String × String) := match program with
        | none => (p, x.entries)
        | some prog => (s!"{p}/bin/concrete build {prog}.con",
            if x.entries.any (·.1 == "bin/concrete") then ((x.corpus.find? (·.1 == prog)).map (·.2)).getD #[] else #[])
      let expected := listed.map fun (n, v) => (entryName t.label n, v)
      let recorded := r.artifacts.filterMap fun (a : Artifact) =>
        if underLabel t.label a.name then (entry a).map (a.name, ·) else none
      let names (xs : Array (String × String)) := xs.map (·.1)
      let missing := (names expected).filter (!(names recorded).contains ·)
      let extra := (names recorded).filter (!(names expected).contains ·)
      let other := (recorded.filter fun (n, v) => expected.any fun (m, w) => m == n && w != v).map (·.1)
      unless missing.isEmpty && extra.isEmpty && other.isEmpty do
        refusals := refusals.push s!"{t.label}: the {name} entries are not what {source} lists here: missing {missing}, extra {extra}, other values {other}"
  return (refusals, unlisted)

/-- An invocation's name in the journal: its start time and process id. -/
private def invocationName : IO String := do
  let t := trimmed (← stdoutOf "date" #["-u", "+%Y%m%dT%H%M%SZ"])
  return s!"{t}-{← IO.Process.getPID}"

/-- What each derivation of `ds` is now, from `hashOf`: its outputs' NAR hashes and its input
closure digest (`none` when one of them is not valid). What `credit` compares observations with. -/
def comparedOf (ds : Array Derivation) (hashOf : String → Option String) : String → Option Compared :=
  let digests := inputDigests ds hashOf
  let byDrv : Std.HashMap String Derivation := ds.foldl (init := {}) fun m d => m.insert d.drv d
  fun drv => do
    let d ← byDrv.get? drv
    let narHashes ← d.outputs.mapM fun p => (p, ·) <$> hashOf p
    return { narHashes, inputs := ← (digests.get? drv).join }

/-- The record entries of `ds`: each output with its NAR hash and, for a derivation that is not
fixed-output, the credited observation with its time and input closure digest. The one assembly
`record` and the planted control use. -/
def entriesOf (ds : Array Derivation) (hashOf : String → Option String)
    (credited : Std.HashMap String Observation) : Array Entry :=
  ds.map fun d =>
    let obs := if d.fixed then none else credited.get? d.drv
    { drv := d.drv, fixed := d.fixed, outputs := d.outputs.map fun p => (p, hashOf p)
      check := (obs.map (·.check)).getD .notRun, checked := obs.map (·.checked)
      inputs := obs.map (·.compared.inputs) }

/-- One side of a tree with the manifest of its entries among `artifacts` when it is `present`:
how `record` fills a side, and how `Record.withManifests` refills one. -/
def treeSide (label : String) (path narHash : Option String) (present : Bool)
    (entry : Artifact → Option String) (artifacts : Array Artifact) : Side :=
  { path, narHash, manifest := if present then manifestOf label entry artifacts else none }

/-- The record's tree sides with every manifest recomputed from its artifacts. -/
def Record.withManifests (r : Record) : Record :=
  { r with trees := r.trees.map fun (t : Tree) =>
      let fill (s : Side) entry := treeSide t.label s.path s.narHash s.manifest.isSome entry r.artifacts
      { t with cached := fill t.cached Artifact.cached, fromSource := fill t.fromSource Artifact.fromSource } }

/-- The qualification of two records' texts against the checkout and what this host holds
(`held`, `Expected.observe`): each parsed strictly and refused unless it covers what the checkout
determines and its tree sides have exactly the entries listed here, then the cross-host findings
with each host's inventory findings and the sides not listed here. The one route `compare` and its
controls take. -/
def qualifyPair (e : Expected) (held : Array Held) (first second : String) : Except String (Array String) := do
  let a ← (Record.parse first).mapError (s!"first record: " ++ ·)
  let b ← (Record.parse second).mapError (s!"second record: " ++ ·)
  let (la, lb) := (a.listed held, b.listed held)
  let gaps := (e.gaps a ++ la.1).map (s!"first record: " ++ ·) ++ (e.gaps b ++ lb.1).map (s!"second record: " ++ ·)
  require gaps.isEmpty s!"records do not cover the checkout:\n{"\n".intercalate gaps.toList}"
  let host (label : String) (r : Record) (unlisted : Array String) :=
    (e.inventoryFindings r ++ unlisted).map (s!"{label}: " ++ ·)
  return host "first host" a la.2 ++ host "second host" b lb.2 ++ (← compare a b)

/-- The compared trees, their entries and the committed-image comparisons, with every compared
store output this store holds and every CLI's `out` directory collected by `treeDigests`, the corpus
run in `work`. What `record` writes, and what the collector control collects with a fault planted
in `treeDigests`. -/
def collectTrees (e : Expected) (repoDir work : FilePath) :
    IO (Array Tree × Array Artifact × Array Golden) := do
  let compared := e.outputs.flatMap fun (_, c, f) => #[c, f]
  let comparedInvalid ← invalidPaths compared
  let comparedInfos ← pathInfos (compared.filter (!comparedInvalid.contains ·))
  let storeSide (label : String) (p : String) (entry : Artifact → Option String)
      (artifacts : Array Artifact) : Side :=
    let narHash := (comparedInfos.get? p).map (·.narHash)
    treeSide label (some p) narHash narHash.isSome entry artifacts
  let digestsOf (p : String) : IO (Array (String × String)) := do
    if comparedInvalid.contains p then pure #[] else treeDigests p
  let mut trees := #[]
  let mut artifacts := #[]
  for (label, cached, fromSource) in e.outputs do
    artifacts := artifacts ++ pairTrees label (← digestsOf cached) (← digestsOf fromSource)
    trees := trees.push { label, cached := storeSide label cached Artifact.cached artifacts
                          fromSource := storeSide label fromSource Artifact.fromSource artifacts }
  -- The corpus through each installed CLI, in the same directory so that paths cannot differ. A
  -- side runs exactly when its package has `bin/concrete`.
  let images ← corpus repoDir e.system
  let some (_, cachedOut, fromSourceOut) := e.outputs.find? (·.1 == "package")
    | throw (IO.userError "no package output")
  let mut goldens := #[]
  for program in e.programs do
    let source := repoDir / "tests/slice0" / (program ++ ".con")
    let packaged (entry : Artifact → Option String) :=
      artifacts.any fun a => a.name == "package/bin/concrete" && (entry a).isSome
    let side (pkg : String) (entry : Artifact → Option String) : IO (Option CliRun) := do
      if packaged entry then some <$> cliBuild (FilePath.mk pkg / "bin/concrete") source (work / program) (treeDigests ·)
      else pure none
    let c ← side cachedOut Artifact.cached
    let f ← side fromSourceOut Artifact.fromSource
    let facts (r : Option CliRun) : Array (String × String) := (r.map (·.facts)).getD #[]
    let label := s!"corpus/{program}"
    artifacts := artifacts ++ pairTrees label (facts c) (facts f)
    trees := trees.push { label, cached := treeSide label none none c.isSome Artifact.cached artifacts
                          fromSource := treeSide label none none f.isSome Artifact.fromSource artifacts }
    -- The CLI builds the checked route only; the unchecked-route programs' images are compared with
    -- the committed ones by the policy check, and their refusals above.
    unless checkedRoutePrograms.contains program do continue
    for (p, backend, image) in images do
      unless p == program do continue
      let built (r : Option CliRun) := r.bind fun r => (r.files.find? (·.1 == backend ++ ".exe")).map (·.2)
      goldens := goldens.push {
        image := s!"{e.system}/{program}-{backend}.exe", golden := (← digest image)
        cached := built c, fromSource := built f }
  return (trees, artifacts, goldens)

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
  realise (ds.map (·.drv)) o.jobs o.cores (some (o.journal / "roots" / "closure"))
  let invalid ← invalidPaths allOutputs
  let substituted ← notBuiltHere (ds.filter (!·.fixed) |>.flatMap (·.outputs)) before
  let sourcePaths := sourcesOf ds
  let infos ← pathInfos (allOutputs.filter (!invalid.contains ·) ++ sourcePaths)
  let hashOf (p : String) : Option String := (infos.get? p).map (·.narHash)
  let current := comparedOf ds hashOf
  -- Rebuild every derivation that is not fixed-output, whose outputs and inputs are valid and that
  -- has no observation credited on this host for exactly these outputs and inputs. A failed
  -- rebuild observed nothing, so it is tried again.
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
  let fresh ← checkAll o.journal (← invocationName) host.machine pending
    (fun drv => (current drv).map (·.inputs)) o.jobs o.cores
  let credited := credit host.machine current (credited.toArray.map (·.2) ++ fresh)
  let derivations := entriesOf ds hashOf credited
  let sources ← sourcePaths.mapM fun p => do
    let some h := hashOf p | throw (IO.userError s!"no NAR hash for the plain input {p}")
    return (p, h)
  let mut binaries := #[]
  for p in sorted (ds.filter (·.fixed) |>.flatMap (·.outputs) |>.filter (!invalid.contains ·)) ++ sourcePaths do
    let n ← binaryCount p
    if n > 0 then binaries := binaries.push (p, n)
  -- The same outputs with the release archive's Lean, from this commit.
  let cachedPackage ← nixEval e.flake s!"packages.{o.system}.concrete"
  let cachedCheck ← nixEval e.flake s!"checks.{o.system}.native-tool-policy"
  realise #[cachedPackage, cachedCheck] o.jobs o.cores
  let (trees, artifacts, goldens) ← collectTrees e repoDir (o.journal / "corpus")
  let finished ← utcNow
  let r : Record := {
    repo := e.repo, tree := e.tree, system := o.system, host, started, finished
    toolchain := e.toolchain
    seed := (seedPaths ds).map fun (drv, p) => { drv, path := p, narHash := hashOf p }
    binaries, derivations, sources, nondeterminism := e.nondeterminism, substituted, trees
    artifacts, goldens }
  IO.FS.writeFile o.out r.text
  let decodes := match Record.parse r.text with
    | .ok _ => #[]
    | .error err => #[s!"the record does not decode: {err}"]
  -- The entries the record holds against the ones this host lists itself (`Record.listed`), as
  -- `compare` checks them.
  let (refused, unlisted) := r.listed (← e.observe (o.journal / "observed"))
  let gaps := decodes ++ e.gaps r ++ refused
  let findings := r.findings ++ e.inventoryFindings r ++ unlisted
  for s in r.seed do IO.println s!"seed: {s.path} {absent s.narHash}"
  for (p, n) in r.binaries do IO.println s!"binary input: {p} ({n} files)"
  for g in gaps do IO.println s!"GAP: {g}"
  for f in findings do IO.println s!"FINDING: {f}"
  for i in r.incomplete do IO.println s!"INCOMPLETE: {i}"
  IO.println s!"record {o.out}: {gaps.size} gaps, {findings.size} findings, {r.incomplete.size} incomplete"
  return if !gaps.isEmpty then 3 else if !r.incomplete.isEmpty then 2
    else if !findings.isEmpty then 1 else 0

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

/-- A NAR hash no store path has: the controls' stand-in for other bytes. -/
private def otherNarHash (c : Char) : String := "sha256-" ++ String.ofList (List.replicate 43 c) ++ "="

/-- The journal controls, on real observations of the record's closure `ds` with its hashes
`hashOf`: crediting needs this host, these output bytes and these input bytes, and an interrupted
write is never extended. -/
private def journalControl (host : String) (journal : FilePath) (ds : Array Derivation)
    (hashOf : String → Option String) : IO Unit := do
  let current := comparedOf ds hashOf
  let observations ← readJournal journal
  let credited := credit host current observations
  -- An identical rebuild of a derivation with an input derivation, so that an input can change.
  let some (_, o) := credited.toList.find? fun (drv, o) =>
      o.check == .identical && (ds.find? (·.drv == drv)).any (!·.inputs.isEmpty)
    | throw (IO.userError "control: the journal credits no identical rebuild with an input on this host")
  let solo := credit host current #[o]
  ensure (solo.contains o.drv) "control: a credited observation alone is not credited"
  -- A journal copied from another machine.
  let copied := { o with host := o.host ++ "-copied" }
  ensure (!(credit host current #[copied]).contains o.drv)
    "control: an observation from another host was credited"
  -- The output was collected and came back with other bytes: the observation names the old hash.
  let (p, _) := o.compared.narHashes[0]!
  let restored := { o with compared := { o.compared with narHashes := o.compared.narHashes.map fun (q, h) =>
    if q == p then (q, otherNarHash 'A') else (q, h) } }
  ensure (!(credit host current #[restored]).contains o.drv)
    "control: an observation of other bytes was credited"
  -- An input was collected and built again with other bytes, the derivation's own outputs
  -- unchanged: the store now differs only below it, which its input closure digest sees.
  let some d := ds.find? (·.drv == o.drv) | throw (IO.userError "control: no derivation")
  let some input := (ds.find? (·.drv == d.inputs[0]!)).bind (·.outputs[0]?)
    | throw (IO.userError s!"control: no output of an input of {o.drv}")
  ensure (!o.compared.narHashes.any (·.1 == input)) "control: the input is an output of the derivation itself"
  let rebuiltInput := comparedOf ds fun q => if q == input then some (otherNarHash 'C') else hashOf q
  ensure ((rebuiltInput o.drv).map (·.narHashes) == some o.compared.narHashes)
    "control: changing an input changed the derivation's own outputs"
  ensure (!(credit host rebuiltInput #[o]).contains o.drv)
    s!"control: a rebuild against another input set ({input} with other bytes) was credited"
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

/-- The planted-nondeterminism control: the planted musl through `record`'s own path (its closure's
input digests, `checkAll` with a journal, `readJournal`, `credit` and `entriesOf`), and the entry
that path assembles must be a finding of the real record `r` that still decodes. The unplanted musl
of the toolchain closure must rebuild identical. -/
private def plantControl (e : Expected) (host : String) (journal : FilePath) (r : Record) : IO Unit := do
  let muslDrv ← nixEval e.flake s!"legacyPackages.{e.system}.toolchainControls.musl"
  let plantedDrv ← nixEval e.flake s!"legacyPackages.{e.system}.toolchainControls.planted-musl"
  let some musl := e.closure.find? (·.drv == muslDrv)
    | throw (IO.userError s!"the control's musl {muslDrv} is not in the toolchain closure")
  ensure (plantedDrv != muslDrv) "the overlay did not change musl"
  realise #[muslDrv, plantedDrv] 1 4
  let unplanted ← checkDerivation musl 4
  ensure (unplanted == .identical) s!"control: the unplanted musl rebuild was {unplanted.label}"
  let closure ← closureOf plantedDrv
  let some planted := closure.find? (·.drv == plantedDrv) | throw (IO.userError "no planted musl")
  let outputs := closure.flatMap (·.outputs)
  let invalid ← invalidPaths outputs
  let infos ← pathInfos (outputs.filter (!invalid.contains ·) ++ sourcesOf closure)
  let hashOf (p : String) : Option String := (infos.get? p).map (·.narHash)
  let current := comparedOf closure hashOf
  let dir := journal / "control-planted"
  if ← dir.pathExists then IO.FS.removeDirAll dir
  discard (checkAll dir "planted" host #[planted] (fun d => (current d).map (·.inputs)) 1 4)
  let entries := entriesOf #[planted] hashOf (credit host current (← readJournal dir))
  IO.FS.removeDirAll dir
  let some entry := entries[0]? | throw (IO.userError "control: no planted entry")
  let .different rebuilt := entry.check
    | throw (IO.userError s!"control: the planted nondeterminism was not detected ({entry.check.label})")
  IO.println s!"planted nondeterminism detected: {rebuilt.toList}"
  let withPlant := { r with derivations := r.derivations.push entry }
  let reread ← IO.ofExcept (Record.parse withPlant.text)
  ensure (reread.findings.size == r.findings.size + rebuilt.size &&
      rebuilt.all fun (p, h) => reread.findings.any fun f => has f p && has f h)
    s!"control: the planted difference is not a finding of the record: {reread.findings}"

/-- The exact-coverage controls, through `qualifyPair` with what this host holds (`held`): an entry
dropped during collection on both sides with the manifests recomputed, so that the record agrees
with itself, is refused by the listing taken here; a side this host does not hold is a finding.
`other` is the real record `r` (text `text`) under a second host's identity, `base` their findings. -/
private def listingControl (e : Expected) (held : Array Held) (r other : Record) (text : String)
    (base : Array String) : IO Unit := do
  let some golden := r.goldens[0]? | throw (IO.userError "control: the record compares no image")
  let some image := goldenEntry r.system golden.image | throw (IO.userError s!"control: {golden.image}")
  let dropped (name : String) := { other with artifacts := other.artifacts.filter (·.name != name) }.withManifests
  let some file := r.artifacts.find? fun a => underLabel "fixtures" a.name && a.cached.isSome
    | throw (IO.userError "control: the record has no fixtures entry")
  refusedWith s!"a record without {file.name}, manifests recomputed" (qualifyPair e held text (dropped file.name).text)
    s!"second record: fixtures: the cached entries are not what"
  let label := "/".intercalate ((image.splitOn "/").take 2)
  let some result := r.artifacts.find? fun a =>
      underLabel label a.name && a.name != image && has a.name "/out/" && a.cached.isSome
    | throw (IO.userError s!"control: {label} has no other out entry")
  refusedWith s!"a record without {result.name}, manifests recomputed" (qualifyPair e held text (dropped result.name).text)
    s!"second record: {label}: the cached entries are not what"
  -- The image dropped with its committed-image digests too, so that only the listing sees it.
  let noImage := { dropped image with goldens := other.goldens.map fun (g : Golden) =>
    if g.image == golden.image then { g with cached := none, fromSource := none } else g }
  refusedWith s!"a record without {image} or its image digests" (qualifyPair e held text noImage.text)
    s!"second record: {label}: the cached entries are not what"
  -- A host that does not hold an output lists nothing of it: a finding, never a pass.
  let some (_, _, fromSourcePackage) := e.outputs.find? (·.1 == "package")
    | throw (IO.userError "control: no package output")
  ensure (!base.any (has · "is not listed here")) s!"control: this host does not list the record's own outputs: {base}"
  let unheld ← IO.ofExcept (qualifyPair e (held.filter (·.path != fromSourcePackage)) text other.text)
  for host in ["first host", "second host"] do
    for t in ["package", label] do
      ensure (unheld.any (· == s!"{host}: {t}: the fromSource side is not listed here: {fromSourcePackage} is not valid in this store"))
        s!"control: {host}'s {t} from-source side not held here is not a finding: {unheld}"
  IO.println "listing controls passed"

/-- Codex's round-4 probe, as a regression of the collector itself: a fault planted in
`treeDigests` that skips `.trace` files, seen by every caller of `treeDigests` while it is planted.
With it planted, both hosts' records are collected by `record`'s own collection (`collectTrees`), `r`
and `other` (the real record under a second host's identity) with the collected trees, and this
host lists what it holds by `compare`'s own observation (`Expected.observe`). The collected records
differ from the real ones by exactly the `.trace` entries, decode and cover the checkout, and
`qualifyPair` must refuse both, naming every skipped entry as missing and nothing else. A listing
that reused `treeDigests` (the design before round 5) would see the same fault and accept them, so
this control fails if `Expected.observe` is reverted to the record's collector. -/
private def collectorControl (e : Expected) (r other : Record) (work : FilePath) : IO Unit := do
  let skip (rel : String) : Bool := rel.endsWith ".trace"
  collectorFault.set skip
  let ((trees, artifacts, goldens), held) ← try
      let collected ← collectTrees e (← IO.currentDir) (work / "collected")
      pure (collected, ← e.observe (work / "observed"))
    finally collectorFault.set fun _ => false
  let skipped := (other.artifacts.filter (skip ·.name)).map (·.name)
  ensure (!skipped.isEmpty && artifacts == other.artifacts.filter (!skip ·.name))
    s!"control: the faulty collection is not the record without its .trace entries {skipped}"
  let first := { r with trees, artifacts, goldens }
  let second := { other with trees, artifacts, goldens }
  for probe in [first, second] do
    let decoded ← IO.ofExcept (Record.parse probe.text)
    ensure (e.gaps decoded).isEmpty s!"control: the faulty record does not cover the checkout: {e.gaps decoded}"
  match qualifyPair e held first.text second.text with
  | .ok _ => throw (IO.userError "control: records whose collector skips .trace files were accepted")
  | .error err =>
    -- Exactly one refusal per record and side of each tree with a skipped entry, each naming only those.
    let expected := #["first record", "second record"].flatMap fun (host : String) =>
      other.trees.flatMap fun (t : Tree) =>
        let missing := skipped.filter (underLabel t.label ·)
        if missing.isEmpty then #[] else sides.map fun (name, _, _) => (host, t.label, name, missing)
    let lines := (err.splitOn "\n").drop 1
    ensure (err.startsWith "records do not cover the checkout:" && lines.length == expected.size &&
        expected.all fun (host, label, name, missing) => lines.any fun l =>
          l.startsWith s!"{host}: {label}: the {name} entries are not what" &&
            l.endsWith s!"missing {missing}, extra #[], other values #[]")
      s!"control: records whose collector skips .trace files were refused with '{err}', not for missing {skipped}"
  IO.println s!"collector control passed: with {skipped} skipped by the planted collector fault, both records are refused by Nix's listing"

/-- The comparison controls, through `qualifyPair` with what this host holds (`held`): `other` is the
real record `r` (text `text`) under a second host's identity, `base` their findings. -/
private def comparisonControl (e : Expected) (held : Array Held) (r other : Record) (text : String)
    (base : Array String) : IO Unit := do
  refusedWith "a record compared with itself" (qualifyPair e held text text) "same host"
  for n in r.nondeterminism do
    ensure (base.any fun f => has f n.output && has f "not fixed")
      s!"control: the listed nondeterministic output {n.output} is not a finding"
  let withHash (p : String) (h : String) := { other with derivations := other.derivations.map fun (d : Entry) =>
    { d with outputs := d.outputs.map fun (q, g) => if q == p then (q, some h) else (q, g) } }
  -- An input of a credited rebuild with other bytes on the second host, its digests unchanged: the
  -- rebuild was not made against what that record holds, so the record is refused.
  let some checked := r.derivations.find? (·.inputs.isSome)
    | throw (IO.userError "control: the record has no credited rebuild")
  let some inputOutput := (e.closure.find? (·.drv == checked.drv)).bind fun d =>
      (d.inputs[0]?).bind fun i => (e.closure.find? (·.drv == i)).bind (·.outputs[0]?)
    | throw (IO.userError s!"control: {checked.drv} has no input derivation")
  refusedWith "an input of a credited rebuild with other bytes" (qualifyPair e held text (withHash inputOutput (otherNarHash 'F')).text)
    s!"{checked.drv}: the credited rebuild was made against input closure"
  -- The toolchain's own output, below no other derivation, with other bytes on the second host.
  let some (top, some topHash) := (r.derivations.find? (·.drv == e.toolchain)).bind (·.outputs[0]?)
    | throw (IO.userError "control: the toolchain output is not valid")
  let found ← IO.ofExcept (qualifyPair e held text (withHash top (otherNarHash 'B')).text)
  let extra := found.filter (!base.contains ·)
  ensure (extra.any (· == s!"NAR hash differs across hosts: {top}: {topHash} vs {otherNarHash 'B'}"))
    s!"control: one changed NAR hash produced {extra}"
  let cachedPackage := { other with trees := other.trees.map fun (t : Tree) =>
    if t.label == "package" then { t with cached := { t.cached with narHash := some (otherNarHash 'E') } } else t }
  let found ← IO.ofExcept (qualifyPair e held text cachedPackage.text)
  ensure ((found.filter (!base.contains ·)).any (has · "cached package differs across hosts"))
    "control: a changed cached package NAR hash is not a cross-host finding"

/-- The controls. `recordPath` is a record this tool wrote at the checked-out tree, `journal` its
journal; every record control alters that real record and changes one thing. -/
def control (system recordPath : String) (journal : FilePath) : IO UInt32 := do
  let e ← Expected.load system
  let host ← hostFacts
  -- 1. Substituters disabled.
  substituterControl e.flake system
  -- 2. The real record and journal.
  let text ← IO.FS.readFile recordPath
  let r ← IO.ofExcept (Record.parse text)
  ensure (e.gaps r).isEmpty s!"control: the record does not cover the checkout: {e.gaps r}"
  let held ← e.observe (journal / "control-observed")
  let (refused, unlisted) := r.listed held
  ensure (refused.isEmpty && unlisted.isEmpty)
    s!"control: the record's entries are not exactly the ones listed here: {refused ++ unlisted}"
  let hashes := r.hashes
  journalControl host.machine journal e.closure fun p => (hashes.get? p).join
  -- 3. The plant.
  plantControl e host.machine journal r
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
  -- Whole-record controls: each re-encoded (so its findings are its own) and changing one thing.
  let some (path, some _) := (r.derivations.find? (fun d => d.outputs.all (·.2.isSome))).map (·.outputs[0]!)
    | throw (IO.userError "control: the record has no valid output")
  let some elsewhere := r.derivations.find? (·.outputs.all (·.1 != path))
    | throw (IO.userError "control: the record has one derivation")
  refusedWith "one path given two NAR hashes" (Record.parse ({ r with derivations := r.derivations.map fun (d : Entry) =>
      if d.drv == elsewhere.drv then { d with outputs := d.outputs.push (path, some (otherNarHash 'D')) } else d }).text)
    s!"{path} is given two NAR hashes"
  let some seed0 := r.seed[0]? | throw (IO.userError "control: the record names no seed")
  let some otherFixed := r.derivations.find? (fun d => d.fixed && d.drv != seed0.drv)
    | throw (IO.userError "control: the record has one fixed-output derivation")
  refusedWith "a seed entry naming another derivation"
    (Record.parse ({ r with seed := r.seed.set! 0 { seed0 with drv := otherFixed.drv } }).text)
    s!"seed entry {seed0.path}: not an output of the fixed-output derivation"
  -- Artifact coverage: Codex's probe drops one corpus result; a re-encoding with recomputed
  -- manifests is refused by the required entries; an empty value by the value check.
  let some program := e.programs.back? | throw (IO.userError "control: no corpus program")
  let stderr := s!"corpus/{program}/stderr"
  ensure (r.artifacts.any (·.name == stderr)) s!"control: the record has no {stderr}"
  let noStderr := { r with artifacts := r.artifacts.filter (·.name != stderr) }
  refusedWith s!"a record without {stderr}" (Record.parse noStderr.text)
    s!"corpus/{program}: the cached manifest is not its entries'"
  refusedWith s!"a record without {stderr}, manifests recomputed" (Record.parse noStderr.withManifests.text)
    s!"corpus/{program}: no cached stderr"
  let some first := r.artifacts[0]? | throw (IO.userError "control: the record has no artifact")
  refusedWith "an artifact with an empty value"
    (Record.parse ({ r with artifacts := r.artifacts.set! 0 { first with cached := some "" } }).withManifests.text)
    s!"artifact {first.name}: malformed value"
  let placeholders := r.trees.map fun (t : Tree) => ({ name := t.label, cached := some "", fromSource := some "" } : Artifact)
  refusedWith "one empty placeholder per tree" (Record.parse ({ r with artifacts := placeholders }).withManifests.text)
    "malformed value"
  -- Codex's round-3 probe on output streams: a symbolic-link value where a digest belongs.
  let asLink := { r with artifacts := r.artifacts.map fun (a : Artifact) =>
    if a.name == stderr then { a with cached := some "symlink to x" } else a }
  refusedWith s!"{stderr} with a symbolic-link value" (Record.parse asLink.withManifests.text)
    s!"artifact {stderr}: malformed value"
  -- Codex's round-3 probe: a checked-route image dropped from the corpus results, the manifests
  -- recomputed; its committed-image comparison names it, so the decoder refuses it.
  let some golden := r.goldens[0]? | throw (IO.userError "control: the record compares no image")
  let some image := goldenEntry r.system golden.image | throw (IO.userError s!"control: {golden.image}")
  let withoutImage := { r with artifacts := r.artifacts.filter (·.name != image) }.withManifests
  refusedWith s!"a record without {image}, manifests recomputed" (Record.parse withoutImage.text)
    s!"{golden.image}: the cached image digest is not {image}'s"
  -- Coverage controls, through `qualifyPair` (the route of `compare`), each with a second host.
  let other := { r with host := { r.host with machine := (hexDigest "other host".toUTF8).get! } }
  let base ← IO.ofExcept (qualifyPair e held text other.text)
  let emptied (version : Nat) : String :=
    let j := mutate j "version" fun _ => toJson version
    let j := ["seed", "derivations", "nondeterminism", "trees", "artifacts", "goldens", "findings",
      "incomplete", "substituted"].foldl (fun j k => mutate j k fun _ => Json.arr #[]) j
    let j := ["binaries", "sources"].foldl (fun j k => mutate j k fun _ => Json.mkObj []) j
    let j := mutate j "toolchain" fun _ => "/nix/store/00000000000000000000000000000000-bogus.drv"
    j.pretty ++ "\n"
  let emptiedOther (version : Nat) : String :=
    let k := Json.parse (emptied version) |>.toOption |>.get!
    (mutate k "host" fun h => mutate h "machine" fun _ => toJson other.host.machine).pretty ++ "\n"
  -- Codex's round-1 probe: two version-1 records with empty arrays and a bogus toolchain.
  refusedWith "two version-1 records with empty arrays" (qualifyPair e held (emptied 1) (emptiedOther 1))
    "unsupported toolchain record version 1"
  refusedWith "two current-version records with empty arrays"
    (qualifyPair e held (emptied recordVersion) (emptiedOther recordVersion)) "do not cover the checkout"
  let some victim := r.derivations.find? (!·.fixed)
    | throw (IO.userError "control: the record has no rebuilt derivation")
  let dropped := { other with derivations := other.derivations.filter (·.drv != victim.drv) }
  refusedWith "a record missing one derivation of the closure" (qualifyPair e held text dropped.text)
    s!"derivation of the closure not recorded: {victim.drv}"
  let noSource := { other with sources := other.sources.pop }
  refusedWith "a record missing one plain input" (qualifyPair e held text noSource.text)
    "recorded plain inputs differ"
  let noGolden := { other with goldens := other.goldens.pop }
  refusedWith "a record missing one committed image" (qualifyPair e held text noGolden.text)
    "committed checked-route images"
  let otherTree := { other with tree := String.ofList (List.replicate 40 'a') }
  refusedWith "a record of another tree" (qualifyPair e held text otherTree.text) "checkout tree"
  let noSeed := { other with seed := other.seed.pop }
  refusedWith "a record missing one seed path" (qualifyPair e held text noSeed.text) "the closure's"
  let lastTree := other.trees.back!
  let noTree := { other with trees := other.trees.pop
                             artifacts := other.artifacts.filter (!underLabel lastTree.label ·.name) }
  refusedWith s!"a record without the tree {lastTree.label} and its entries" (qualifyPair e held text noTree.text)
    "recorded trees"
  let movedOutput := { other with trees := other.trees.map fun (t : Tree) =>
    if t.label == "package" then { t with cached := { t.cached with path := some victim.drv } } else t }
  refusedWith "a record naming another cached package output" (qualifyPair e held text movedOutput.text)
    "package: recorded outputs"
  let some checked := r.derivations.find? (·.inputs.isSome)
    | throw (IO.userError "control: the record has no credited rebuild")
  let otherInputs := { other with derivations := other.derivations.map fun (d : Entry) =>
    if d.drv == checked.drv then { d with inputs := some (sha256Text "other inputs").get! } else d }
  refusedWith "a rebuild credited against another input closure" (qualifyPair e held text otherInputs.text)
    s!"{checked.drv}: the credited rebuild was made against input closure"
  let unlisted := { other with nondeterminism := if other.nondeterminism.isEmpty
    then #[{ drv := victim.drv, output := victim.outputs[0]!.1, cause := "control" }]
    else other.nondeterminism.pop }
  refusedWith "a record with another nondeterminism list" (qualifyPair e held text unlisted.text)
    "recorded nondeterminism list differs"
  listingControl e held r other text base
  collectorControl e r other (journal / "control-collector")
  comparisonControl e held r other text base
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
    let held ← IO.FS.withTempDir e.observe
    match qualifyPair e held (← IO.FS.readFile a) (← IO.FS.readFile b) with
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
