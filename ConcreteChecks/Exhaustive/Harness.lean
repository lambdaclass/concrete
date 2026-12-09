import ConcreteChecks.Exhaustive.Expect
import Std.Sync.Mutex

/-!
# Slice 0 exhaustive harness: differential run of the enumerated space

Builds every enumerated case on its route, runs both images, and compares the observation with
`Exhaustive.expect`. A checked case is built by the real `concrete build` (both backends in one
invocation); an unchecked case by the unchecked builder (`Exhaustive.Unchecked`), compiled as the
executable of a separate Lake project that requires this workspace (`prepare`). The entry point is
the script `scripts/checks/compiler/slice0_exhaustive.lean`, run from the repository root inside
`nix develop` (which supplies the native tool policy both builders require) after
`lake build concrete ConcreteChecks.Exhaustive.Harness`:

```
lake env lean --run scripts/checks/compiler/slice0_exhaustive.lean SUBCOMMAND ...
```

This module defines no top-level `main`, so it is not a second executable of the workspace:
the import-fidelity census (scripts/checks/compiler/import_fidelity.sh, ISS-0085) refuses a
second exported `main` beside the compiler's `Main.main`, and its owners pass imports every
workspace module into one environment. The unchecked builder's `main` lives in the generated
project under `.lake/`, outside the workspace's targets, as the checked-publication control
`scripts/checks/compiler/native_unchecked_control.lean` does. The harness logic stays here,
elaborated and checked by the default `lake build`; `lean --run` interprets it, which costs
seconds per shard beside hours of builds. Subcommands:

```
count [--atoms N]
show ID [--atoms N]
prepare
selftest [--concrete PATH] [--unchecked PATH]
run --shard I/N --log DIR [--atoms N] [--jobs J] [--seconds S]
    [--concrete PATH] [--unchecked PATH] [--work DIR]
summary DIR
```

`prepare` writes the unchecked builder's project to `.lake/slice0-exhaustive-unchecked` and
builds it with `lake`; `--unchecked` defaults to its executable.

`run` handles the ids `≡ I (mod N)` and appends one line per case to `DIR/shard-I-of-N.tsv`
(`id, family, route, verdict, expected`, followed by the observation and the source when the
verdict is not `pass`). The log's header names the harness version, the bound, the number of
cases and a hash of every case (route and bytes), so a log written by another enumeration is
refused. A rerun with the same arguments skips every id whose last line has a final verdict
(`pass`, `MISMATCH`, `GAP`) and retries `TIMEOUT` and `INFRA`; a final line whose recorded
expectation is not the current specification's answer is refused (use a fresh directory). A
malformed line, an id outside the shard or a duplicate final verdict is refused. `--seconds`
stops taking new cases after that many seconds, so a slice can be resumed later.

Verdicts. `pass`: the observation is the specification's answer. `MISMATCH`: it is not (a
finding). `GAP`: the specification gives no comparable answer (`Expected.gap`). `TIMEOUT`: the
build or an image did not finish in time, or a process it started kept its output open after it
ended. `INFRA`: the harness could not run the case. Every verdict except `pass` fails.

Exit status of `run` and `summary`: 0 when every case of the shard (of the whole space, for
`summary`) has a `pass` line; 1 when any case's last line is another verdict (including lines
recorded by an earlier run); 3 when no case failed but some case has not run yet (an incomplete
qualification, not a pass). `count` fails when the specification leaves any case without an
answer (`gap`) or `lex` cannot represent one.

Processes. Each case runs its builder as `BUILDER build main.con -o out` in its worker's
directory, so the source path is the specification's `mainSourcePath` and there is no
`Concrete.toml`. Every process starts in its own session (`setsid`), so its process group is
its session; at the deadline the whole group is killed (`kill -KILL -- -PGID`). How a process
ended is read from `/proc/PID/stat` (field 52, its wait status) while it is a zombie, before it
is reaped, because Lean's `Child.wait` reports a death by signal `s` as `128 + s`, the same value
as `exit (128 + s)`: a SIGABRT death would otherwise read as the trap status 134. This needs
Linux 3.5 or later.
-/

open System Exhaustive

namespace Exhaustive.Harness

def version : String := "slice0-exhaustive v2"

/-! ## Processes -/

/-- How a process ended. -/
inductive Ending where
  /-- It exited with this status. -/
  | exited (status : Nat)
  /-- A signal killed it. -/
  | signaled (signal : Nat)
  /-- It did not end, or did not close its output, before the deadline. -/
  | timedOut
  /-- The image was not there to run. -/
  | missing
  deriving BEq, Repr

def Ending.render : Ending → String
  | .exited n => toString n
  | .signaled s => s!"signal{s}"
  | .timedOut => "timeout"
  | .missing => "missing"

structure Run where
  ending : Ending
  stdout : ByteArray
  stderr : ByteArray
  /-- Its output pipes were still open after it ended (a process it started held them), so its
  group was killed for that; the run then counts as timed out. -/
  heldOpen : Bool := false

/-- The ending recorded in `/proc/PID/stat` when `pid` is an unreaped zombie, else `none`.
Field 52 (`exit_code`) is the wait status: the low seven bits are the terminating signal, or
zero and bits 8 to 15 are the exit status. -/
def zombieEnding (pid : UInt32) : IO (Option Ending) := do
  let stat ← IO.FS.readFile s!"/proc/{pid}/stat"
  -- The command name (field 2) is parenthesized and may contain spaces and parentheses.
  let fields := ((stat.splitOn ")").getLastD "").trimAscii.toString.splitOn " "
  unless fields.length ≥ 50 do throw (IO.userError s!"/proc/{pid}/stat has {fields.length + 2} fields")
  unless fields[0]! == "Z" do return none
  let some status := fields[49]!.toNat? | throw (IO.userError s!"/proc/{pid}/stat exit_code {fields[49]!}")
  return some (if status % 128 == 0 then .exited (status / 256 % 256) else .signaled (status % 128))

/-- Kill every process of the group `pgid`. -/
def killGroup (pgid : UInt32) (signal : String := "KILL") : IO Unit := do
  let kill ← IO.Process.spawn
    { cmd := "kill", args := #[s!"-{signal}", "--", s!"-{pgid}"], stdin := .null, stdout := .null, stderr := .null }
  discard kill.wait

/-- Run a process in its own session with a deadline, reading both pipes concurrently.
`started` receives the process id once it runs (the signal control uses it). -/
def runProcess (cmd : String) (args : Array String) (cwd : FilePath) (timeoutMs : Nat)
    (started : UInt32 → IO Unit := fun _ => pure ()) : IO Run := do
  let child ← IO.Process.spawn
    { cmd, args, cwd, stdin := .null, stdout := .piped, stderr := .piped, setsid := true }
  let pid := child.pid
  let out ← IO.asTask child.stdout.readBinToEnd .dedicated
  let err ← IO.asTask child.stderr.readBinToEnd .dedicated
  started pid
  let deadline := (← IO.monoMsNow) + timeoutMs
  let mut delay := 1
  let mut ending := Ending.timedOut
  repeat
    if let some e ← zombieEnding pid then
      ending := e
      break
    if (← IO.monoMsNow) > deadline then
      killGroup pid
      break
    IO.sleep delay.toUInt32
    delay := min (delay * 2) 20
  -- The zombie keeps the group's id from being reused while the stragglers are killed.
  let reaped ← child.wait
  match ending with
  | .exited n => unless reaped.toNat == n do
      throw (IO.userError s!"{cmd}: /proc reported exit {n}, wait reported {reaped}")
  | .signaled s => unless reaped.toNat == 128 + s do
      throw (IO.userError s!"{cmd}: /proc reported signal {s}, wait reported {reaped}")
  | _ => pure ()
  -- The pipes close when every process holding them has ended: wait until the deadline (one
  -- second after a deadline kill). A process the child left behind may still hold them: then
  -- kill the group (nonempty, so its id is not reused) and allow one second more. A process
  -- that left the session can hold them past that; its pipes are abandoned, never waited on.
  let drained := fun _ : Unit => do return (← IO.hasFinished out) && (← IO.hasFinished err)
  let now ← IO.monoMsNow
  let drainBy := if ending == .timedOut then now + 1000 else deadline
  while !(← drained ()) && (← IO.monoMsNow) ≤ drainBy do IO.sleep 5
  let heldOpen := !(← drained ())
  if heldOpen then
    killGroup pid
    ending := .timedOut
    let grace := (← IO.monoMsNow) + 1000
    while !(← drained ()) && (← IO.monoMsNow) ≤ grace do IO.sleep 5
    unless ← drained () do return ⟨.timedOut, .empty, .empty, true⟩
  return ⟨ending, ← IO.ofExcept out.get, ← IO.ofExcept err.get, heldOpen⟩

/-! ## Observations and verdicts -/

structure Config where
  concrete : FilePath
  unchecked : FilePath
  buildTimeoutMs : Nat := 300000
  imageTimeoutMs : Nat := 20000

def Config.builder (cfg : Config) : Route → FilePath
  | .checked => cfg.concrete
  | .unchecked => cfg.unchecked

structure Observation where
  build : Run
  outputExists : Bool
  images : List (String × Run)

def Run.summary (r : Run) : String :=
  s!"{r.ending.render}/{r.stdout.size}/{r.stderr.size}{if r.heldOpen then "/held-open" else ""}"

def Observation.render (o : Observation) : String :=
  let build := s!"build={o.build.summary}"
  let err : String := String.ofList ((text o.build.stderr).toList.reverse.dropWhile (· == (Char.ofNat 10))).reverse
  let refusal := if o.build.ending == .exited 0 || err.isEmpty then "" else s!" {err.quote}"
  let images := o.images.foldl (fun acc (name, r) =>
    acc ++ s!" {name}={r.summary}" ++ (if r.stderr.isEmpty then "" else s!" {(text r.stderr).quote}")) ""
  build ++ refusal ++ (if o.outputExists then " out" else "") ++ images

def backends : List String := ["lcb", "llvm"]

/-- Build `c` in `dir` with its route's builder and run both images. An image the build did not
write is `missing`, a finding rather than a harness failure. -/
def observe (cfg : Config) (dir : FilePath) (c : Case) : IO Observation := do
  IO.FS.writeFile (dir / "main.con") c.program.text
  if ← (dir / "out").pathExists then IO.FS.removeDirAll (dir / "out")
  let build ← runProcess (cfg.builder c.route).toString #["build", "main.con", "-o", "out"] dir
    cfg.buildTimeoutMs
  let mut images := []
  if build.ending == .exited 0 then
    for b in backends do
      let image := dir / "out" / s!"{b}.exe"
      let r ← if ← image.pathExists then runProcess image.toString #[] dir cfg.imageTimeoutMs
        else pure ⟨.missing, .empty, .empty, false⟩
      images := images ++ [(b, r)]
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

/-- A final verdict is not retried by a resumed run. -/
def Verdict.final (v : Verdict) : Bool := v == .pass || v == .mismatch || v == .gap

/-- The verdict of a built case's images: a mismatch if the build was not accepted, if an image
is absent from the observation, or if a finished image is not `ok`; else a timeout if an image did
not finish; else a pass. -/
def judgeImages (o : Observation) (ok : Run → Bool) : Verdict :=
  if o.build.ending != .exited 0 || o.images.map Prod.fst != backends then .mismatch
  else if o.images.any fun (_, r) => r.ending != .timedOut && !ok r then .mismatch
  else if o.images.any fun (_, r) => r.ending == .timedOut then .timeout
  else .pass

/-- Compare one observation with the specification's answer. -/
def judge (e : Expected) (o : Observation) : Verdict :=
  if o.build.ending == .timedOut then .timeout else
  match e with
  | .gap _ => .gap
  | .exit n => judgeImages o fun r => r.ending == .exited n && r.stdout.isEmpty && r.stderr.isEmpty
  | .trap n bytes => judgeImages o fun r =>
    r.ending == .exited n && r.stdout.isEmpty && r.stderr.data == bytes.data
  | .refuse rule start stop =>
    let err := text o.build.stderr
    let cite := s!" [rule {rule}, file 0, bytes {start}..{stop}]\n"
    let ok := o.build.ending == .exited 1 && o.build.stdout.isEmpty && !o.outputExists &&
      err.endsWith cite && (err.splitOn "\n").length == 2
    if ok then .pass else .mismatch

/-! ## Logs -/

/-- A hash of every case of the space, route and bytes, in id order. -/
def spaceHash (cases : Array Case) : UInt64 :=
  cases.foldl (fun h c => mixHash h (hash (c.route.render ++ "\n" ++ c.program.text))) 0

def hex (n : UInt64) : String :=
  let digits := Nat.toDigits 16 n.toNat
  String.ofList (List.replicate (16 - digits.length) '0' ++ digits)

/-- The first line of a shard log. -/
structure Header where
  version : String
  atoms : Nat
  cases : Nat
  space : String
  index : Nat
  shards : Nat
  deriving BEq

def Header.render (h : Header) : String :=
  s!"# {h.version} atoms={h.atoms} cases={h.cases} space={h.space} shard={h.index}/{h.shards}"

def Header.parse? (line : String) : Option Header := do
  let ["#", name, v, atoms, cases, space, shard] := line.splitOn " " | none
  let some atoms := (atoms.dropPrefix? "atoms=").bind (·.toString.toNat?) | none
  let some cases := (cases.dropPrefix? "cases=").bind (·.toString.toNat?) | none
  let some space := (space.dropPrefix? "space=").map (·.toString) | none
  let some shard := (shard.dropPrefix? "shard=").map (·.toString) | none
  let [i, n] := shard.splitOn "/" | none
  let (some i, some n) := (i.toNat?, n.toNat?) | none
  return ⟨s!"{name} {v}", atoms, cases, space, i, n⟩

def Header.owns (h : Header) (id : Nat) : Bool := id < h.cases && id % h.shards == h.index

/-- The last line recorded for one id. -/
structure Entry where
  verdict : Verdict
  expected : String
  line : String

/-- Read a shard log: its header, and the last line of every id. A line that is not
`id, family, route, verdict, expected, ...` with an id of this shard, or a second line for an id
whose earlier line was final, is refused. -/
def readLog (path : FilePath) : IO (Header × Std.HashMap Nat Entry) := do
  let lines := (← IO.FS.readFile path).splitOn "\n"
  let some header := lines.head?.bind Header.parse? | throw (IO.userError s!"{path}: no header")
  let mut last : Std.HashMap Nat Entry := {}
  for l in lines.drop 1 do
    if l.isEmpty then continue
    let id :: _ :: _ :: v :: e :: _ := l.splitOn "\t" | throw (IO.userError s!"{path}: malformed line {l.quote}")
    let (some n, some v) := (id.toNat?, Verdict.parse? v) | throw (IO.userError s!"{path}: malformed line {l.quote}")
    unless header.owns n do throw (IO.userError s!"{path}: id {n} is not in shard {header.index}/{header.shards}")
    if let some prior := last[n]? then
      if prior.verdict.final then throw (IO.userError s!"{path}: id {n} recorded again after a final verdict")
    last := last.insert n ⟨v, e, l⟩
  return (header, last)

/-- How a set of cases stands: verdict counts, failing lines, and how many have not run. -/
structure Standing where
  counts : Std.HashMap String Nat := {}
  failures : Array String := #[]
  notRun : Nat := 0

def Standing.add (s : Standing) (id : Nat) (entries : Std.HashMap Nat Entry) (label : String := "") :
    Standing :=
  match entries[id]? with
  | none => { s with notRun := s.notRun + 1 }
  | some e =>
    { s with counts := s.counts.insert e.verdict.render (s.counts.getD e.verdict.render 0 + 1),
             failures := if e.verdict == .pass then s.failures else s.failures.push (label ++ e.line) }

def Standing.print (s : Standing) : IO Unit := do
  for (v, n) in s.counts.toList do IO.println s!"  {v}\t{n}"
  if s.notRun > 0 then IO.println s!"  not run\t{s.notRun}"
  for f in s.failures do IO.println f

/-- 0 when everything passed, 1 when anything failed, 3 when nothing failed but some case has not
run. -/
def Standing.status (s : Standing) : UInt32 :=
  if !s.failures.isEmpty then 1 else if s.notRun > 0 then 3 else 0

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

/-- The generated project of the unchecked builder, relative to the repository root. -/
def uncheckedProject : FilePath := ".lake" / "slice0-exhaustive-unchecked"

def existingPath (path : FilePath) (hint : String) : IO FilePath := do
  unless ← path.pathExists do throw (IO.userError s!"no executable at {path}; {hint}")
  IO.FS.realPath path

def config (args : List String) : IO Config := do
  let concrete ← existingPath ((flag args "--concrete").getD ".lake/build/bin/concrete")
    "run `lake build concrete`"
  let unchecked ← existingPath ((flag args "--unchecked").getD
    (uncheckedProject / ".lake" / "build" / "bin" / "slice0-exhaustive-unchecked").toString)
    "run the `prepare` subcommand"
  return { concrete, unchecked }

/-! ## Subcommands -/

def count (args : List String) : IO UInt32 := do
  let atoms ← natFlag args "--atoms" defaultAtoms
  let cases := enumerate atoms
  let mut classes : Std.HashMap (String × Char × String) Nat := {}
  let mut failures := 0
  for c in cases do
    let cls := match expect c with
      | .ok (.exit _) => "exit"
      | .ok (.trap ..) => "trap"
      | .ok (.refuse rule _ _) => s!"refuse {rule}"
      | .ok (.gap why) => s!"gap {why}"
      | .error e => s!"harness error {e}"
    if cls.startsWith "harness" || cls.startsWith "gap" then failures := failures + 1
    let key := (c.route.render, c.program.family, cls)
    classes := classes.insert key (classes.getD key 0 + 1)
  IO.println s!"{version} atoms={atoms} cases={cases.size} space={hex (spaceHash cases)}"
  for route in [Route.checked, .unchecked] do
    for fam in ['A', 'G', 'S', 'T'] do
      let n := (cases.filter fun c => c.route == route && c.program.family == fam).size
      IO.println s!"{route.render} family {fam}: {n}"
      let rows := (classes.toList.filter fun ((r, f, _), _) => r == route.render && f == fam).toArray.qsort
        (·.1.2.2 < ·.1.2.2)
      for ((_, _, cls), n) in rows do IO.println s!"  {n}\t{cls}"
  if failures > 0 then IO.println s!"{failures} cases without a comparable answer"
  return if failures == 0 then 0 else 1

def showCase (args : List String) : IO UInt32 := do
  let some id := (args.head?.bind String.toNat?) | throw (IO.userError "show expects an id")
  let cases := enumerate (← natFlag args "--atoms" defaultAtoms)
  let some c := cases[id]? | throw (IO.userError s!"no case {id} (of {cases.size})")
  IO.print c.program.text
  IO.println s!"-- family {c.program.family}, {c.route.render} route; expected: \
    {match expect c with | .ok e => e.render | .error e => s!"harness error {e}"}"
  return 0

/-- Write the unchecked builder's project and build its executable with `lake`. -/
def prepare (_args : List String) : IO UInt32 := do
  let root ← IO.FS.realPath "."
  let dir := root / uncheckedProject
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / "lakefile.toml") s!"# Generated by the `prepare` subcommand of scripts/checks/compiler/slice0_exhaustive.lean.
name = \"slice0-exhaustive-unchecked\"
defaultTargets = [\"slice0-exhaustive-unchecked\"]

[[require]]
name = \"concrete\"
path = {root.toString.quote}

[[require]]
name = \"lean-compiler-backend\"
path = {(root / ".lake" / "packages" / "lean-compiler-backend").toString.quote}

[[lean_exe]]
name = \"slice0-exhaustive-unchecked\"
root = \"Main\"
"
  IO.FS.writeFile (dir / "Main.lean") "import ConcreteChecks.Exhaustive.Unchecked

def main (args : List String) : IO UInt32 := Exhaustive.Unchecked.cli args
"
  IO.FS.writeFile (dir / "lean-toolchain") (← IO.FS.readFile (root / "lean-toolchain"))
  let lake ← IO.Process.spawn { cmd := "lake", args := #["-d", dir.toString, "build"] }
  let status ← lake.wait
  IO.println s!"prepare: {dir / ".lake" / "build" / "bin" / "slice0-exhaustive-unchecked"} (lake exit {status})"
  return status

/-- A `pass` line omits the observation, which matched the expectation. -/
def lineFor (id : Nat) (c : Case) (v : Verdict) (e : String) (o : String) : String :=
  let common := s!"{id}\t{c.program.family}\t{c.route.render}\t{v.render}\t{e}"
  if v == .pass then common else s!"{common}\t{o}\t{c.program.text.quote}"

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
  let cfg ← config args
  let cases := enumerate atoms
  let header : Header := ⟨version, atoms, cases.size, hex (spaceHash cases), index, shards⟩
  IO.FS.createDirAll log
  let path : FilePath := log / s!"shard-{index}-of-{shards}.tsv"
  unless ← path.pathExists do IO.FS.writeFile path (header.render ++ "\n")
  let (recorded, prior) ← readLog path
  unless recorded == header do
    throw (IO.userError s!"{path} was written by another enumeration or harness: {recorded.render}")
  let ids := (List.range cases.size).filter header.owns |>.toArray
  -- The specification's answer for every id of the shard, compared with the recorded final lines.
  let mut expected : Std.HashMap Nat (Except String Expected) := {}
  for id in ids do
    let some c := cases[id]? | continue
    let e := expect c
    expected := expected.insert id e
    if let some entry := prior[id]? then
      let now := match e with | .ok e => e.render | .error why => s!"harness {why.quote}"
      if entry.verdict.final && entry.expected != now then
        throw (IO.userError s!"{path}: id {id} was recorded against {entry.expected.quote}, \
          the specification now answers {now.quote}; use a fresh log directory")
  let todo := ids.filter fun id => !(prior[id]?.any (·.verdict.final))
  let work ← match flag args "--work" with
    | some w => do IO.FS.createDirAll w; IO.FS.realPath w
    | none => IO.FS.createTempDir
  let handle ← IO.FS.Handle.mk path .append
  let sink ← Std.Mutex.new handle
  let next ← IO.mkRef 0
  let entries ← IO.mkRef prior
  let start ← IO.monoMsNow
  let deadline := if seconds == 0 then none else some (start + seconds * 1000)
  IO.eprintln s!"{header.render}: {todo.size} to run ({ids.size - todo.size} already final), {jobs} jobs, work {work}"
  let worker (k : Nat) : IO Unit := do
    let dir := work / s!"job{k}"
    IO.FS.createDirAll dir
    repeat
      if let some d := deadline then
        if (← IO.monoMsNow) ≥ d then break
      let slot ← next.modifyGet fun n => (n, n + 1)
      let some id := todo[slot]? | break
      let some c := cases[id]? | break
      let (verdict, e, o) ← match expected.getD id (.error "no expectation") with
        | .error why => pure (Verdict.infra, s!"harness {why.quote}", "-")
        | .ok e => do
          try
            let o ← observe cfg dir c
            pure (judge e o, e.render, o.render)
          catch err => pure (Verdict.infra, e.render, (toString err).quote)
      let line := lineFor id c verdict e o
      sink.atomically do
        let h ← get
        h.putStrLn line
        h.flush
      entries.modify fun m => m.insert id ⟨verdict, e, line⟩
  let tasks ← (List.range (max jobs 1)).mapM fun k => IO.asTask (worker k) .dedicated
  for t in tasks do IO.ofExcept t.get
  let elapsed := (← IO.monoMsNow) - start
  let ran := min (← next.get) todo.size
  let perSecond := if elapsed == 0 then 0 else ran * 1000000 / elapsed
  IO.println s!"{header.render}: ran {ran} of {todo.size} in {elapsed / 1000}.{(elapsed % 1000) / 100} s, \
    {perSecond / 1000}.{(perSecond % 1000) / 10} cases/s; the shard now stands at"
  if flag args "--work" |>.isNone then IO.FS.removeDirAll work
  let final ← entries.get
  let standing := ids.foldl (fun (s : Standing) id => s.add id final) {}
  standing.print
  return standing.status

/-- Merge the shard logs of one directory. Every log must be a shard of one `N`, of the current
enumeration and harness version, in its own file `shard-I-of-N.tsv`, or the summary is refused.
A shard without a log counts its cases as not run. -/
def summary (args : List String) : IO UInt32 := do
  let some dir := args.head? | throw (IO.userError "summary expects a log directory")
  let mut logs : Array (String × Header × Std.HashMap Nat Entry) := #[]
  for entry in ← System.FilePath.readDir dir do
    unless entry.fileName.endsWith ".tsv" do continue
    let (h, m) ← readLog entry.path
    unless entry.fileName == s!"shard-{h.index}-of-{h.shards}.tsv" do
      throw (IO.userError s!"{entry.fileName} holds shard {h.index}/{h.shards}")
    logs := logs.push (entry.fileName, h, m)
  let some (_, first, _) := logs[0]? | throw (IO.userError s!"no shard log in {dir}")
  for (name, h, _) in logs do
    unless { h with index := 0 } == { first with index := 0 } do
      throw (IO.userError s!"{name}: header {h.render} disagrees with {first.render}")
  unless first.version == version do throw (IO.userError s!"logs of {first.version}, harness {version}")
  let cases := enumerate first.atoms
  unless first.cases == cases.size && first.space == hex (spaceHash cases) do
    throw (IO.userError s!"the logs were written by another enumeration than the current one at atoms={first.atoms}")
  -- A shard without a log counts as not run: an incomplete qualification, not a failure.
  let mut standing : Standing := {}
  for index in List.range first.shards do
    let h := { first with index }
    let name := s!"shard-{index}-of-{first.shards}.tsv"
    let ids := (List.range h.cases).filter h.owns
    let m := ((logs.find? (·.2.1.index == index)).map (·.2.2)).getD {}
    IO.println s!"{name}: {m.size} of {ids.length} cases recorded{if logs.any (·.2.1.index == index) then "" else " (no log)"}"
    standing := ids.foldl (fun (s : Standing) id => s.add id m s!"{name}\t") standing
  IO.println s!"# {first.version} atoms={first.atoms} cases={first.cases} space={first.space} shards={first.shards}"
  standing.print
  return standing.status

/-- Positive and negative controls through the same route as `run`: the specification's answers
for five cases, their real observations, planted wrong answers on the expectation side, planted
faults on the observation side (each one field of a real observation changed), and the process
endings `runProcess` must tell apart. -/
def selftest (args : List String) : IO UInt32 := do
  let cfg ← config args
  let program (rhs : List String) : Program := ⟨'A', (header ++ ret rhs ++ ["}"]).toArray⟩
  let accepted := program ["20", "+", "22"]
  let overflow := program ["200", "+", "100"]
  let wide := program ["256"]
  let work ← IO.FS.createTempDir
  let failures ← IO.mkRef 0
  let check (label : String) (ok : Bool) : IO Unit := do
    IO.println s!"  {if ok then "ok  " else "FAIL"} {label}"
    unless ok do failures.modify (· + 1)
  let additionFits := ruleText ⟨``ConcreteSpec.Core.Slice0Rules.AdditionFits, 1⟩
  let literalTyped := ruleText ⟨``ConcreteSpec.Core.Slice0Rules.LiteralTyped, 1⟩
  let trapBytes := "concrete: trap: overflow at main.con:2:16 (site 0)\n".toUTF8
  -- The specification's answers, against literals.
  let ea ← IO.ofExcept (expect ⟨.checked, accepted⟩)
  let er ← IO.ofExcept (expect ⟨.checked, overflow⟩)
  let eu ← IO.ofExcept (expect ⟨.unchecked, accepted⟩)
  let et ← IO.ofExcept (expect ⟨.unchecked, overflow⟩)
  let ew ← IO.ofExcept (expect ⟨.unchecked, wide⟩)
  check s!"spec, checked: return 20 + 22 → {ea.render}" (ea == .exit 42)
  check s!"spec, checked: return 200 + 100 → {er.render}" (er == .refuse additionFits 35 36)
  check s!"spec, unchecked: return 20 + 22 → {eu.render}" (eu == .exit 42)
  check s!"spec, unchecked: return 200 + 100 → {et.render}" (et == .trap 134 trapBytes)
  check s!"spec, unchecked: return 256 → {ew.render}" (ew == .refuse literalTyped 31 34)
  -- Real observations, each the specification's answer.
  let oa ← observe cfg work ⟨.checked, accepted⟩
  let or_ ← observe cfg work ⟨.checked, overflow⟩
  let ou ← observe cfg work ⟨.unchecked, accepted⟩
  let ot ← observe cfg work ⟨.unchecked, overflow⟩
  let ow ← observe cfg work ⟨.unchecked, wide⟩
  for (e, o) in [(ea, oa), (er, or_), (eu, ou), (et, ot), (ew, ow)] do
    check s!"observed {o.render} matches {e.render}" (judge e o == .pass)
  -- Planted wrong answers on the expectation side.
  for (label, planted, o) in [("exit 43 for the accepted program", Expected.exit 43, oa),
      ("a refusal for the accepted program", .refuse additionFits 35 36, oa),
      ("another span for the refused program", .refuse additionFits 31 34, or_),
      ("another rule for the refused program", .refuse literalTyped 35 36, or_),
      ("exit 44 for the refused program", .exit 44, or_),
      ("exit 134 for the trapping program", .exit 134, ot),
      ("another trap line for the trapping program",
        .trap 134 "concrete: trap: overflow at main.con:2:12 (site 0)\n".toUTF8, ot),
      ("trap status 135 for the trapping program", .trap 135 trapBytes, ot)] do
    check s!"planted expectation: {label} is a mismatch" (judge planted o == .mismatch)
  -- Planted faults on the observation side: one field of a real observation changed.
  let setImage (o : Observation) (b : String) (f : Run → Run) : Observation :=
    { o with images := o.images.map fun (n, r) => (n, if n == b then f r else r) }
  let x := "x".toUTF8
  let faults : List (String × Expected × Observation × Verdict) := [
    ("the llvm image not run", ea, { oa with images := oa.images.filter (·.1 != "llvm") }, .mismatch),
    ("the lcb image not run", et, { ot with images := ot.images.filter (·.1 != "lcb") }, .mismatch),
    ("the llvm image exits 43", ea, setImage oa "llvm" ({ · with ending := .exited 43 }), .mismatch),
    ("the lcb image writes stdout on exit", ea, setImage oa "lcb" ({ · with stdout := x }), .mismatch),
    ("the lcb image writes stderr on exit", ea, setImage oa "lcb" ({ · with stderr := x }), .mismatch),
    ("the llvm image missing", ea, setImage oa "llvm" ({ · with ending := .missing }), .mismatch),
    ("the lcb image killed by SIGABRT with the trap line", et,
      setImage ot "lcb" ({ · with ending := .signaled 6 }), .mismatch),
    ("the llvm image exits 135 with the trap line", et, setImage ot "llvm" ({ · with ending := .exited 135 }), .mismatch),
    ("the llvm image writes stdout on a trap", et, setImage ot "llvm" ({ · with stdout := x }), .mismatch),
    ("the lcb trap line with one byte changed", et,
      setImage ot "lcb" fun r => { r with stderr := r.stderr.set! 0 (r.stderr.get! 0 + 1) }, .mismatch),
    ("the refusal exits 2", er, { or_ with build := { or_.build with ending := .exited 2 } }, .mismatch),
    ("the refusal writes stdout", er, { or_ with build := { or_.build with stdout := x } }, .mismatch),
    ("the refusal leaves an output directory", er, { or_ with outputExists := true }, .mismatch),
    ("the refusal writes a second line", er,
      { or_ with build := { or_.build with stderr := "note\n".toUTF8 ++ or_.build.stderr } }, .mismatch),
    ("the build of the accepted program refused", ea, { oa with build := or_.build, images := [] }, .mismatch),
    ("the llvm image times out", ea, setImage oa "llvm" ({ · with ending := .timedOut }), .timeout),
    ("the build times out", er, { or_ with build := { or_.build with ending := .timedOut } }, .timeout),
    ("the lcb image exits 43 and the llvm image times out", ea,
      setImage (setImage oa "lcb" ({ · with ending := .exited 43 })) "llvm" ({ · with ending := .timedOut }), .mismatch)]
  for (label, e, o, v) in faults do
    check s!"planted observation: {label} is {v.render}" (judge e o == v)
  -- Process endings.
  let abrt ← runProcess "sleep" #["30"] work 20000 fun pid => killGroup pid "ABRT"
  check s!"a process killed by SIGABRT ends {abrt.ending.render}, not exit 134" (abrt.ending == .signaled 6)
  let began ← IO.monoMsNow
  let group ← runProcess "find" #[".", "-maxdepth", "0", "-exec", "sleep", "60", ";"] work 300
  let took := (← IO.monoMsNow) - began
  check s!"a deadline kills the whole group (find and its sleep): {group.summary} after {took} ms"
    (group.ending == .timedOut && !group.heldOpen && took < 10000)
  let began ← IO.monoMsNow
  let escaped ← runProcess "setsid" #["-f", "sleep", "20"] work 300
  let took := (← IO.monoMsNow) - began
  check s!"a process that leaves the session holding the pipes does not hang the harness: {escaped.summary} after {took} ms"
    (escaped.ending == .timedOut && escaped.heldOpen && took < 10000)
  let none_ ← observe { cfg with concrete := "true" } work ⟨.checked, accepted⟩
  check s!"a build that exits 0 without images is a mismatch: {none_.render}" (judge ea none_ == .mismatch)
  IO.FS.removeDirAll work
  return if (← failures.get) == 0 then 0 else 1

/-- The entry point of `scripts/checks/compiler/slice0_exhaustive.lean`. -/
def main (args : List String) : IO UInt32 := do
  match args with
  | "count" :: rest => count rest
  | "show" :: rest => showCase rest
  | "prepare" :: rest => prepare rest
  | "run" :: rest => run rest
  | "summary" :: rest => summary rest
  | "selftest" :: rest => selftest rest
  | _ =>
    IO.eprintln "usage: slice0_exhaustive.lean count|show ID|prepare|run|summary DIR|selftest \
      (see ConcreteChecks/Exhaustive/Harness.lean)"
    return 2

end Exhaustive.Harness
