import ConcreteChecks.Exhaustive.Expect
import Std.Sync.Mutex

/-!
# Slice 0 exhaustive harness: differential run of the enumerated space

Builds every enumerated program with the real `concrete build` (both backends in one
invocation, the checked route), runs both images, and compares with `Exhaustive.expect`.
The entry point is the script `scripts/checks/compiler/slice0_exhaustive.lean`, run from the
repository root inside `nix develop` (which supplies the native tool policy the CLI requires)
after `lake build concrete ConcreteChecks.Exhaustive.Harness`:

```
lake env lean --run scripts/checks/compiler/slice0_exhaustive.lean SUBCOMMAND ...
```

This module defines no top-level `main`, so it is not a second executable of the workspace:
the import-fidelity census (scripts/checks/compiler/import_fidelity.sh, ISS-0085) refuses a
second exported `main` beside the compiler's `Main.main`, and its owners pass imports every
workspace module into one environment. The logic stays here, elaborated and checked by the
default `lake build`; `lean --run` interprets it, which costs seconds per shard beside hours of
builds (`count`, which runs `expect` on every program, takes 150 s at bound 4 interpreted
against 6 s native; a shard runs `expect` only on its own ids). Subcommands:

```
count [--atoms N]
show ID [--atoms N]
selftest [--concrete PATH]
run --shard I/N --log DIR [--atoms N] [--jobs J] [--seconds S]
    [--concrete PATH] [--work DIR]
summary DIR
```

`run` handles the ids `≡ I (mod N)` and appends one line per program to
`DIR/shard-I-of-N.tsv`: `id, family, verdict, expected`, followed by the observation
and the source when the verdict is not `pass`. A rerun with the same arguments skips every id
already recorded with a final verdict (`pass`, `MISMATCH`, `GAP`) and retries
`TIMEOUT` and `INFRA` lines. `--seconds` stops taking new programs after that many
seconds, so a slice can be resumed later.

Verdicts. `pass`: the observation is the specification's answer. `MISMATCH`: it
is not (a finding). `GAP`: the specification gives no comparable answer
(`Expected.gap`). `TIMEOUT`: the build or an image did not finish in time.
`INFRA`: the harness could not run the case.

Each case runs `concrete build main.con -o out` in its worker's directory, so the
source path is the specification's `mainSourcePath` and there is no `Concrete.toml`.
-/

open System Exhaustive

namespace Exhaustive.Harness

def version : String := "slice0-exhaustive v1"

structure Run where
  /-- `none` when the process was killed at the deadline. -/
  status : Option UInt32
  stdout : ByteArray
  stderr : ByteArray

def text (b : ByteArray) : String := (String.fromUTF8? b).getD s!"<{b.size} non-UTF-8 bytes>"

/-- Run a process with a deadline, reading both pipes concurrently. -/
def runProcess (cmd : String) (args : Array String) (cwd : FilePath) (timeoutMs : Nat) : IO Run := do
  let child ← IO.Process.spawn
    { cmd, args, cwd, stdin := .null, stdout := .piped, stderr := .piped, setsid := true }
  let out ← IO.asTask child.stdout.readBinToEnd .dedicated
  let err ← IO.asTask child.stderr.readBinToEnd .dedicated
  let deadline := (← IO.monoMsNow) + timeoutMs
  let mut delay := 1
  let mut status := none
  repeat
    if let some s ← child.tryWait then
      status := some s
      break
    if (← IO.monoMsNow) > deadline then
      child.kill
      discard child.wait
      break
    IO.sleep delay.toUInt32
    delay := min (delay * 2) 20
  return ⟨status, ← IO.ofExcept out.get, ← IO.ofExcept err.get⟩

structure Config where
  concrete : FilePath
  buildTimeoutMs : Nat := 300000
  imageTimeoutMs : Nat := 20000

structure Observation where
  build : Run
  outputExists : Bool
  images : List (String × Run)

def Run.summary (r : Run) : String :=
  let status := match r.status with | some s => toString s | none => "timeout"
  s!"{status}/{r.stdout.size}/{r.stderr.size}"

def Observation.render (o : Observation) : String :=
  let build := s!"build={o.build.summary}"
  let err : String := String.ofList ((text o.build.stderr).toList.reverse.dropWhile (· == (Char.ofNat 10))).reverse
  let refusal := if o.build.status == some 0 || err.isEmpty then "" else s!" {err.quote}"
  let images := o.images.foldl (fun acc (name, r) =>
    acc ++ s!" {name}={r.summary}" ++ (if r.stderr.isEmpty then "" else s!" {(text r.stderr).quote}")) ""
  build ++ refusal ++ (if o.outputExists then " out" else "") ++ images

def backends : List String := ["lcb", "llvm"]

/-- Build `p` in `dir` and run both images. -/
def observe (cfg : Config) (dir : FilePath) (p : Program) : IO Observation := do
  IO.FS.writeFile (dir / "main.con") p.text
  if ← (dir / "out").pathExists then IO.FS.removeDirAll (dir / "out")
  let build ← runProcess cfg.concrete.toString #["build", "main.con", "-o", "out"] dir cfg.buildTimeoutMs
  let mut images := []
  if build.status == some 0 then
    for b in backends do
      let image := (dir / "out" / s!"{b}.exe").toString
      images := images ++ [(b, ← runProcess image #[] dir cfg.imageTimeoutMs)]
  let outputExists ← (dir / "out").pathExists
  if outputExists then IO.FS.removeDirAll (dir / "out")
  return ⟨build, outputExists, images⟩

inductive Verdict where
  | pass | mismatch | gap | timeout | infra
  deriving BEq

def Verdict.render : Verdict → String
  | .pass => "pass" | .mismatch => "MISMATCH" | .gap => "GAP" | .timeout => "TIMEOUT" | .infra => "INFRA"

def Verdict.parse? : String → Option Verdict
  | "pass" => some .pass | "MISMATCH" => some .mismatch | "GAP" => some .gap
  | "TIMEOUT" => some .timeout | "INFRA" => some .infra | _ => none

def Verdict.final (v : Verdict) : Bool := v == .pass || v == .mismatch || v == .gap

/-- Compare one observation with the specification's answer. -/
def judge (e : Expected) (o : Observation) : Verdict :=
  let runs := o.build :: o.images.map Prod.snd
  if runs.any (·.status.isNone) then .timeout else
  match e with
  | .gap _ => .gap
  | .exit n =>
    let ok := o.build.status == some 0 && o.images.length == backends.length &&
      o.images.all fun (_, r) => r.status == some n.toUInt32 && r.stdout.isEmpty && r.stderr.isEmpty
    if ok then .pass else .mismatch
  | .trap line =>
    let ok := o.build.status == some 0 && o.images.length == backends.length &&
      o.images.all fun (_, r) => r.status == some 134 && r.stdout.isEmpty && text r.stderr == line
    if ok then .pass else .mismatch
  | .refuse rule start stop =>
    let err := text o.build.stderr
    let cite := s!" [rule {rule}, file 0, bytes {start}..{stop}]\n"
    let ok := o.build.status == some 1 && o.build.stdout.isEmpty && !o.outputExists &&
      err.endsWith cite && (err.splitOn "\n").length == 2
    if ok then .pass else .mismatch

/-! ## Arguments -/

def flag (args : List String) (name : String) : Option String :=
  match args.dropWhile (· != name) with
  | _ :: v :: _ => some v
  | _ => none

def natFlag (args : List String) (name : String) (default : Nat) : IO Nat :=
  match flag args name with
  | none => pure default
  | some v => match v.toNat? with
    | some n => pure n
    | none => throw (IO.userError s!"{name} expects a natural number, got {v}")

def defaultAtoms : Nat := 4

def concretePath (args : List String) : IO FilePath := do
  let path : FilePath := (flag args "--concrete").getD ".lake/build/bin/concrete"
  unless ← path.pathExists do throw (IO.userError s!"no compiler at {path}; run `lake build concrete`")
  IO.FS.realPath path

/-! ## Subcommands -/

def count (args : List String) : IO UInt32 := do
  let atoms ← natFlag args "--atoms" defaultAtoms
  let programs := enumerate atoms
  let mut classes : Std.HashMap (Char × String) Nat := {}
  let mut failures := 0
  for p in programs do
    let cls := match expect p with
      | .ok (.exit _) => "exit"
      | .ok (.trap _) => "trap"
      | .ok (.refuse rule _ _) => s!"refuse {rule}"
      | .ok (.gap why) => s!"gap {why}"
      | .error e => s!"harness error {e}"
    if cls.startsWith "harness" then failures := failures + 1
    classes := classes.insert (p.family, cls) (classes.getD (p.family, cls) 0 + 1)
  IO.println s!"{version} atoms={atoms} programs={programs.size}"
  for fam in ['A', 'G', 'S', 'T'] do
    IO.println s!"family {fam}: {(programs.filter (·.family == fam)).size}"
    let rows := (classes.toList.filter (·.1.1 == fam)).toArray.qsort (·.1.2 < ·.1.2)
    for ((_, cls), n) in rows do IO.println s!"  {n}\t{cls}"
  return if failures == 0 then 0 else 1

def showCase (args : List String) : IO UInt32 := do
  let some id := (args.head?.bind String.toNat?) | throw (IO.userError "show expects an id")
  let programs := enumerate (← natFlag args "--atoms" defaultAtoms)
  let some p := programs[id]? | throw (IO.userError s!"no program {id} (of {programs.size})")
  IO.print p.text
  IO.println s!"-- family {p.family}; expected: {match expect p with | .ok e => e.render | .error e => s!"harness error {e}"}"
  return 0

/-- A `pass` line omits the observation, which matched the expectation. -/
def lineFor (id : Nat) (p : Program) (v : Verdict) (e : String) (o : String) : String :=
  if v == .pass then s!"{id}\t{p.family}\tpass\t{e}"
  else s!"{id}\t{p.family}\t{v.render}\t{e}\t{o}\t{p.text.quote}"

/-- The ids with a final verdict in an existing shard log, after checking its header. -/
def finished (path : FilePath) (headerLine : String) : IO (Std.HashSet Nat) := do
  unless ← path.pathExists do
    IO.FS.writeFile path (headerLine ++ "\n")
    return {}
  let lines := (← IO.FS.readFile path).splitOn "\n"
  unless lines.head? == some headerLine do
    throw (IO.userError s!"{path} was written by another enumeration: {lines.head?}")
  let mut done := {}
  for l in lines.drop 1 do
    match l.splitOn "\t" with
    | id :: _ :: v :: _ =>
      if let (some n, some v) := (id.toNat?, Verdict.parse? v) then
        if v.final then done := done.insert n
    | _ => pure ()
  return done

def run (args : List String) : IO UInt32 := do
  let some shard := flag args "--shard" | throw (IO.userError "run needs --shard I/N")
  let some log := flag args "--log" | throw (IO.userError "run needs --log DIR")
  let (index, shards) ← match shard.splitOn "/" with
    | [i, n] => match i.toNat?, n.toNat? with
      | some i, some n => if i < n then pure (i, n) else throw (IO.userError "--shard I/N needs I < N")
      | _, _ => throw (IO.userError "--shard I/N")
    | _ => throw (IO.userError "--shard I/N")
  let atoms ← natFlag args "--atoms" defaultAtoms
  let jobs ← natFlag args "--jobs" 1
  let seconds ← natFlag args "--seconds" 0
  let cfg : Config := { concrete := ← concretePath args }
  IO.FS.createDirAll log
  let path : FilePath := log / s!"shard-{index}-of-{shards}.tsv"
  let headerLine := s!"# {version} atoms={atoms} shard={index}/{shards}"
  let done ← finished path headerLine
  let programs := enumerate atoms
  let todo := ((List.range programs.size).filter fun i => i % shards == index && !done.contains i).toArray
  let work ← match flag args "--work" with
    | some w => do IO.FS.createDirAll w; IO.FS.realPath w
    | none => IO.FS.createTempDir
  let handle ← IO.FS.Handle.mk path .append
  let sink ← Std.Mutex.new handle
  let next ← IO.mkRef 0
  let tally ← IO.mkRef (Std.HashMap.emptyWithCapacity (α := String) (β := Nat))
  let start ← IO.monoMsNow
  let deadline := if seconds == 0 then none else some (start + seconds * 1000)
  IO.eprintln s!"{headerLine}: {todo.size} to run ({done.size} already final), {jobs} jobs, work {work}"
  let worker (k : Nat) : IO Unit := do
    let dir := work / s!"job{k}"
    IO.FS.createDirAll dir
    repeat
      if let some d := deadline then
        if (← IO.monoMsNow) ≥ d then break
      let slot ← next.modifyGet fun n => (n, n + 1)
      let some id := todo[slot]? | break
      let some p := programs[id]? | break
      let (verdict, e, o) ← match expect p with
        | .error why => pure (Verdict.infra, s!"harness {why.quote}", "-")
        | .ok e => do
          try
            let o ← observe cfg dir p
            pure (judge e o, e.render, o.render)
          catch err => pure (Verdict.infra, e.render, (toString err).quote)
      sink.atomically do
        let h ← get
        h.putStrLn (lineFor id p verdict e o)
        h.flush
      tally.modify fun t => t.insert verdict.render (t.getD verdict.render 0 + 1)
  let tasks ← (List.range (max jobs 1)).mapM fun k => IO.asTask (worker k) .dedicated
  for t in tasks do IO.ofExcept t.get
  let elapsed := (← IO.monoMsNow) - start
  let ran := (← tally.get).fold (fun acc _ n => acc + n) 0
  let perSecond := if elapsed == 0 then 0 else ran * 1000000 / elapsed
  IO.println s!"{headerLine}: ran {ran} of {todo.size} in {elapsed / 1000}.{(elapsed % 1000) / 100} s, \
    {perSecond / 1000}.{(perSecond % 1000) / 10} programs/s"
  for (v, n) in (← tally.get).toList do IO.println s!"  {v}\t{n}"
  if flag args "--work" |>.isNone then IO.FS.removeDirAll work
  let mismatches := (← tally.get).getD "MISMATCH" 0 + (← tally.get).getD "INFRA" 0
  return if mismatches == 0 then 0 else 1

def summary (args : List String) : IO UInt32 := do
  let some dir := args.head? | throw (IO.userError "summary expects a log directory")
  let mut verdicts : Std.HashMap String Nat := {}
  let mut findings : Array String := #[]
  for entry in ← System.FilePath.readDir dir do
    unless entry.fileName.endsWith ".tsv" do continue
    let lines := (← IO.FS.readFile entry.path).splitOn "\n"
    let mut last : Std.HashMap Nat (String × String) := {}
    for l in lines.drop 1 do
      if let id :: _ :: v :: _ := l.splitOn "\t" then
        if let some n := id.toNat? then last := last.insert n (v, l)
    for (_, (v, l)) in last.toList do
      verdicts := verdicts.insert v (verdicts.getD v 0 + 1)
      unless v == "pass" do findings := findings.push s!"{entry.fileName}\t{l}"
    IO.println s!"{entry.fileName}: {lines.head?.getD ""}, {last.size} programs"
  for (v, n) in verdicts.toList do IO.println s!"  {v}\t{n}"
  for f in findings do IO.println f
  return if verdicts.contains "MISMATCH" || verdicts.contains "INFRA" then 1 else 0

/-- Positive and negative controls through the same route as `run`: the specification's
answers for two programs, their observations, and planted wrong answers. -/
def selftest (args : List String) : IO UInt32 := do
  let cfg : Config := { concrete := ← concretePath args }
  let accepted : Program := ⟨'A', (header ++ ret ["20", "+", "22"] ++ ["}"]).toArray⟩
  let refused : Program := ⟨'A', (header ++ ret ["200", "+", "100"] ++ ["}"]).toArray⟩
  let work ← IO.FS.createTempDir
  let mut failures := 0
  let check (label : String) (ok : Bool) : IO Nat := do
    IO.println s!"  {if ok then "ok  " else "FAIL"} {label}"
    return if ok then 0 else 1
  let ea ← IO.ofExcept (expect accepted)
  let er ← IO.ofExcept (expect refused)
  failures := failures + (← check s!"spec: return 20 + 22 → {ea.render}" (ea == .exit 42))
  let additionFits := ruleText ⟨``ConcreteSpec.Core.Slice0Rules.AdditionFits, 1⟩
  failures := failures + (← check s!"spec: return 200 + 100 → {er.render}"
    (er == .refuse additionFits 35 36))
  let oa ← observe cfg work accepted
  let or_ ← observe cfg work refused
  failures := failures + (← check s!"observed {oa.render} matches" (judge ea oa == .pass))
  failures := failures + (← check s!"observed {or_.render} matches" (judge er or_ == .pass))
  for (label, planted, o) in [("exit 43 for the accepted program", Expected.exit 43, oa),
      ("a refusal for the accepted program", .refuse additionFits 35 36, oa),
      ("a trap for the accepted program", .trap "concrete: trap: overflow at main.con:1:28 (site 0)\n", oa),
      ("another span for the refused program", .refuse additionFits 31 34, or_),
      ("another rule for the refused program",
        .refuse (ruleText ⟨``ConcreteSpec.Core.Slice0Rules.LiteralTyped, 1⟩) 35 36, or_),
      ("exit 44 for the refused program", .exit 44, or_)] do
    failures := failures + (← check s!"planted {label} is a mismatch" (judge planted o == .mismatch))
  IO.FS.removeDirAll work
  return if failures == 0 then 0 else 1

/-- The entry point of `scripts/checks/compiler/slice0_exhaustive.lean`. -/
def main (args : List String) : IO UInt32 := do
  match args with
  | "count" :: rest => count rest
  | "show" :: rest => showCase rest
  | "run" :: rest => run rest
  | "summary" :: rest => summary rest
  | "selftest" :: rest => selftest rest
  | _ =>
    IO.eprintln "usage: slice0_exhaustive.lean count|show ID|run|summary DIR|selftest \
      (see ConcreteChecks/Exhaustive/Harness.lean)"
    return 2

end Exhaustive.Harness
