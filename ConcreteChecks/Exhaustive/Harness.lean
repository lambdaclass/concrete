import ConcreteChecks.Exhaustive.Compare
import ConcreteChecks.Exhaustive.Space
import Std.Sync.Mutex
import Concrete.CheckAnswer
import Concrete.Native.Policy
import Lean.Elab.Command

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
count [--tokens N | --atoms N]
show ID [--tokens N | --atoms N]
prepare
selftest [--concrete PATH] [--unchecked PATH]
bundle --out DIR [--concrete PATH] [--unchecked PATH]
run --shard I/N --log DIR [--tokens N | --atoms N] [--jobs J] [--seconds S]
    [--concrete PATH] [--unchecked PATH] [--builders DIR] [--work DIR]
summary DIR [--identity KEY]
trace FILE
inventory [--jobs J] [--concrete PATH] [--unchecked PATH] [--builders DIR]
```

`inventory` holds the fixture inventory (docs/grammar/slice0-fixtures.json, the expected result of every
program under tests/slice0 on each route) against the specification, with a planted error for each
field (`Exhaustive.Compare`), and then against both builders: it builds every program at its own path
on each route, runs both images, and judges each observation as `run` judges a case's.

The space is the slice-0 grammar's programs of at most N tokens over the representatives of
`Grammar.slice0Alphabet` (`--tokens N`; its content is the theorem `Grammar.enumeration_correct`) or
the hand-chosen families at N leaves (`--atoms N`; the default, at 4). `Space` defines both. A run
and its logs are of one space. Every subcommand refuses an option it does not have, one given twice
and one without a value (`parseOptions`). A bound may be too small for any program (`--tokens 7`):
`count` then counts 0 cases, and `run` refuses a shard that holds no case, as `summary` refuses such a
space.

`trace` answers whether every line of FILE is an observation a log may record (`ObservationTrace.parse?`),
for the planted-bug runner (`scripts/checks/compiler/wrong_compiler.lean`), which imports only Lean's core.

`prepare` writes the unchecked builder's project to `.lake/slice0-exhaustive-unchecked` and
builds it with `lake`; `--unchecked` defaults to its executable.

The builders a run executes (`stage`). Before it hashes anything, `run` (and `selftest`, and
`bundle`) copies both builders into a fresh private directory (`IO.FS.createTempDir`, mode 0700),
together with the dynamic loader the native tool policy pins among its runtime libraries and every
library that loader maps for either builder (`ld.so --list`). It then makes every copy and the
directory read-only, checks that the loader maps every library from the directory itself and that
the loader's digest is the policy's, and hashes the copies. Every case runs
`LOADER --library-path DIR BUILDER build main.con -o out` from those copies, so a builder replaced
at its original path during a run changes nothing the run executes, and the host's C library is
not used. `LD_PRELOAD` and `LD_AUDIT` are refused, because the loader would map code the identity
does not name. Other environment variables are inherited and are not part of the identity, and
neither is a library a builder would open later by `dlopen` (glibc's NSS and `iconv` modules, from
the loader's store path). The harness does not check whether a builder opens one.
The stage is `build/bin` of a fresh private directory, because `concrete build` reads the library of
the Lake build its executable belongs to (`Native.Library.searchPath`): it hashes those `.olean`
files into the receipt and refuses to build without them. The stage links this workspace's library
there (`linkLibrary`) and does not copy it (it is hundreds of megabytes). The library is therefore not part of the
identity. It decides the receipt's environment digest, which no observation here contains; a library
that cannot be read refuses the build, which fails the case.
`--builders DIR` takes the builders and their runtime closure from a directory `bundle` wrote
(`concrete`, `unchecked`, the loader, the libraries and `manifest`: the identity declaration and
one `DIGEST  NAME` line for each file, sorted by name). The run stages that directory as above and
refuses it unless the staged manifest is exactly the bundle's. This also refuses a bundle built for
another native tool policy or target.

`run` handles the ids `≡ I (mod N)` and appends one line per case to `DIR/shard-I-of-N.tsv`
(`id, family, route, verdict, identity, expected, trace`, followed by the rendered observation and
the source when the verdict is not `pass`). The trace (`ObservationTrace`) records the observation
the verdict was judged on, on every line, `pass` lines included: for the build and each image, how
it ended, the raw wait status `/proc` showed, and the SHA-256 of its stdout and of its stderr, and
the bytes of the build's stderr (a refusal is judged by its text); an `INFRA` line, which has no
observation, records `-`. `run` judges the trace as the line records it (`Observation.trace` reads
it back before `judge`), so a later reading of the line judges exactly what `run` judged. The log's
header names the harness version
(`slice0-exhaustive v6`), the space and its bound, the number of
cases and a hash of every case (route and bytes), so a log written by another enumeration is
refused. Every line is bound to the identity of what produced it (`Identity`): the SHA-256 of the
staged `concrete` executable, of the staged unchecked builder, of the staged runtime closure (the
loader and its libraries, as the manifest lists them) and of the native tool policy file, and the
native target. Each run declares its identity in the log (`# identity KEY components`, KEY the SHA-256
of the components) unless the log already does, and every line carries KEY. A rerun with the same
arguments counts only the lines of its own identity: it discards the others, says how many, and
runs their cases again. No recorded verdict is taken as it stands: every line of its own identity
is judged again (`Log.judged`: `verdictOf`, the function `run` gives each new line its verdict by,
on the line's recorded observation against the specification's current answer), and a line whose
recorded expectation is not that answer, or whose recorded verdict is not the verdict so judged, is
refused, naming its file, line number and id (use a fresh directory). Among those lines it skips
every id whose last line has a final verdict (`pass`, `MISMATCH`, `GAP`) and retries `TIMEOUT` and
`INFRA`; the shard's standing at the end is its log's, read and judged again. A log
without a final newline, a noncanonical header or declaration (so also a header of `0` shards), a
log of another harness version (every log before `v6`: a `v5` refusal is recorded without its
stage, and before `v5` a `pass` line records no observation and was judged by an observer that could
take another child's ending), an identity declared twice, a
malformed line or trace (`parseLog`), an id outside the shard, a line under an undeclared
identity, or a duplicate final verdict under one identity is refused. `--seconds` stops taking new
cases after that many seconds, so a slice can be resumed later.

`summary` merges the logs of one directory. It reads each as `run` does (`parseLog`, which refuses
another harness version) and refuses logs of different shard counts, bounds or enumerations, a case
count other than the enumeration's own, two logs of one
shard, and a missing shard. It counts the lines of one identity: `--identity KEY`, or else the only
identity with lines (with no line anywhere, the only declared identity); with several, it lists
them and refuses. Lines of other identities are not counted, and their number is reported. Every
line of the counted identity is judged again as resume judges it (`Log.judged`, against `expect`,
the oracle `run` uses), and a line recorded against another answer or with another verdict is
refused; a case passes only if `judge` passes the observation its last line records. Shards
run with different binaries or runtime closures therefore count as one qualification only if those
are byte-identical; the `slice0-exhaustive` workflow builds them once and distributes one bundle.

Verdicts. `pass`: the observation is the specification's answer. `MISMATCH`: it is not (a
finding). `GAP`: the specification gives no comparable answer (`Expected.gap`). `TIMEOUT`: the
build or an image did not finish in time, or a process it started kept its output open after it
ended. `INFRA`: the harness could not run the case. Every verdict except `pass` fails. `run`
stops at its first `INFRA` line: no worker takes a new case after it is written (cases already
started finish and are recorded; claims and that line are serialized by `Ledger`), and `run` names
that line, the first `INFRA` line it wrote to the log, on standard error and exits 1, since that
line is the case's last. A later run retries it with the cases not run.

Exit status of `run` and `summary`: 0 when every case of the shard (of the whole space, for
`summary`) has a `pass` line; 1 when any case's last line under the counted identity is another verdict (including
lines recorded by an earlier run); 3 when no case failed but some case has not run yet (an incomplete
qualification, not a pass). `count` fails when the specification leaves any case without an
answer (`gap`) or `lex` cannot represent one.

Processes. Each case runs its staged builder as `build main.con -o out` in its worker's
directory, so the source path is the specification's `mainSourcePath` and there is no
`Concrete.toml`. Every process starts in its own session (`setsid`), so its process group is
its session; at the deadline the whole group is killed (`kill -KILL -- -PGID`). How a process
ended is read from `/proc/PID/stat` (field 52, its wait status) while it is a zombie, before it
is reaped, because Lean's `Child.wait` reports a death by signal `s` as `128 + s`, the same value
as `exit (128 + s)`: a SIGABRT death would otherwise read as the trap status 134. This needs
Linux 3.17 or later (`/proc/thread-self`). Each child executes its program through a link named
by a token no other child of the harness process has (`freshToken`, one counter for every
`Spawner`), which the kernel records as the process name. Every read of one call is bound to one
process by its id, its start time (field 22, as first read) and that token, and an ending is taken
only from a zombie so bound (`watch`). So a call does not take another child's ending, unless a
process sets its own name to another child's token, which nothing the harness runs does. A child
that renames itself or executes another program loses its token and is refused (`INFRA`); the
builders and images do neither. A refused call stops its own child (`SIGTERM`, then, if the child
has not ended 10 s later, `SIGKILL` to it and its group) and reaps it. A wait status no process
ends with (`Ending.ofWait?`) is refused, live and in a log. The process id is read through
`childPid`, not Lean's `Child.pid`, which leaks the child and its two pipe descriptors on every
call (Lean 4.35). In CI run 48467509245
(aarch64, bound 4) that exhausted the descriptor limit: shard 6 of 8 recorded 31,273 passes, then
every later case was `INFRA` (`too many open files`). One leak remains by design: a process that
leaves its session and holds the pipes past the grace period keeps them, and the thread reading
each one, for the rest of the run (`runProcess`; that case is `TIMEOUT`).
-/

open System Exhaustive

namespace Exhaustive.Harness

def version : String := "slice0-exhaustive v6"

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
  /-- The raw wait status `/proc` showed of its zombie (`watch`), if it ended before the deadline. -/
  wait : Option Nat := none

/-- The first file named `name` in a directory of `PATH`. -/
def onPath (name : String) : IO FilePath := do
  for d in ((← IO.getEnv "PATH").getD "").splitOn ":" do
    let path := FilePath.mk d / name
    if !d.isEmpty && (← path.pathExists) then return path
  throw (IO.userError s!"no {name} on PATH")

/-- The fields of `/proc/PID/stat` that `runProcess` reads. -/
structure Stat where
  /-- Field 2, the command name: what the kernel set at the process's last `execve`, the last
  component of the path it executed (at most 15 bytes), or before any `execve` the name of the
  thread that forked it. -/
  name : String
  /-- Fields 3 to 6. -/
  state : String
  parent : String
  group : String
  session : String
  /-- Field 22 (`starttime`): when the process was forked, in clock ticks after boot. A process id
  is reused only by a process forked later, so the id and this field name one process. -/
  start : String
  /-- Field 52 (`exit_code`): a zombie's wait status. -/
  exitCode : String

/-- Read `/proc/PID/stat`. Refused: a file that does not start with `PID (`, has no `)` after the
name, or has fewer than 52 fields. -/
def readStat (pid : UInt32) : IO Stat := do
  let path := s!"/proc/{pid}/stat"
  let text ← IO.FS.readFile path
  let malformed := IO.userError s!"{path}: {text.quote}"
  -- The name is parenthesized and may contain spaces and parentheses: it ends at the last `)`.
  let some afterPid := text.dropPrefix? s!"{pid} (" | throw malformed
  let parts := afterPid.toString.splitOn ")"
  let fields := (parts.getLastD "").trimAscii.toString.splitOn " "
  unless parts.length ≥ 2 && fields.length ≥ 50 do throw malformed
  return ⟨")".intercalate parts.dropLast, fields[0]!, fields[1]!, fields[2]!, fields[3]!, fields[19]!,
    fields[49]!⟩

/-- The ending a terminal wait status gives, if it is one a process can end with on Linux: below
65536, and either zero in its low eight bits and the exit status in bits 8 to 15, or a signal from 1
to 64 (`SIGRTMAX`) in its low seven bits, zero in bits 8 to 15, and bit 7 the core-dump flag. So a
core-dump flag without a signal, an exit status beside a signal, a signal above 64, and the
stopped and continued forms (`0x7f` and `0xffff`) are refused. Accepted although no process ends so:
the core-dump flag beside a signal whose default action dumps no core. -/
def Ending.ofWait? (status : Nat) : Option Ending :=
  if status ≥ 65536 then none
  else if status % 256 == 0 then some (.exited (status / 256))
  else if status / 256 == 0 && 1 ≤ status % 128 && status % 128 ≤ 64 then some (.signaled (status % 128))
  else none

/-- The process a `runProcess` call watches: its id, its start time (`Stat.start`) as first read,
and the token it executes its program under (`Spawner`). -/
structure Binding where
  pid : UInt32
  start : String
  token : String

/-- How `runProcess` sees its child. -/
inductive Seen where
  /-- Forked but not yet executing its program: it still has the forking thread's name. -/
  | starting
  /-- Running its program, under its token. -/
  | running
  /-- A zombie under its token, with its raw wait status (field 52). -/
  | ended (status : Nat)

/-- What `/proc/PID/stat` shows of `pid`, taken as the child that the calling `runProcess` forked
from the thread named `forker` of this process (`parent`) and that executes its program under the
name `token`, which no other process this harness process starts has (`freshToken`), and returned
with the start time it shows. `start?` is the start time of an earlier read of the same call, if
any. Refused: a process whose parent is not `parent`; a start time other than `start?` (another
process now has the id); a process named neither `token` nor `forker`, or a zombie not named `token`
(in either case it is not this call's child, or this call's child never executed its program); a
zombie under `token` that does not lead its own session and process group, as every child
`runProcess` starts does. So every read of one call is of one process, bound by its id, start time
and token. `stat` reads `/proc/PID/stat` (`readStat`; the start-time control substitutes a later
start time). -/
def watch (parent : UInt32) (forker token : String) (pid : UInt32) (start? : Option String)
    (stat : UInt32 → IO Stat := readStat) : IO (String × Seen) := do
  let s ← stat pid
  unless s.parent == toString parent do
    throw (IO.userError s!"/proc/{pid}/stat: parent {s.parent}, not this process ({parent})")
  if let some start := start? then
    unless s.start == start do
      throw (IO.userError s!"/proc/{pid}/stat: started at {s.start}, not {start}: another process has the id")
  if s.name == token then
    unless s.state == "Z" do return (s.start, .running)
    unless s.group == toString pid && s.session == toString pid do
      throw (IO.userError s!"/proc/{pid}/stat: group {s.group}, session {s.session}, not its own")
    let some status := s.exitCode.toNat? | throw (IO.userError s!"/proc/{pid}/stat exit_code {s.exitCode}")
    return (s.start, .ended status)
  if s.name == forker && s.state != "Z" then return (s.start, .starting)
  throw (IO.userError s!"process {pid} is named {s.name.quote} (state {s.state}), not {token}: it is not \
    the child this runProcess call started, or that child never executed its program")

/-- How the runtime lays out an `IO.Process.Child`: its three standard stream fields (a handle,
or `()` for a stream that is not piped), then the process id as a 32-bit scalar, which is where
`lean_io_process_child_pid` reads it (`3 * sizeof(void *)` bytes into the fields). -/
structure ChildLayout where
  stdin : NonScalar
  stdout : NonScalar
  stderr : NonScalar
  pid : UInt32

unsafe def childPidUnsafe {cfg : IO.Process.StdioConfig} (child : @& IO.Process.Child cfg) : UInt32 :=
  (unsafeCast child : ChildLayout).pid

/-- The process id of `child`, read without consuming `child`. Lean 4.35's `IO.Process.Child.pid`
declares the child owned, but its runtime function (`lean_io_process_child_pid`) only reads the
field and never releases the child, so every call leaks the `Child` and the handles it holds: with
`stdout` and `stderr` piped, two open descriptors per process. `lean --run` cannot bind a new
`@[extern]` to that function with a borrowed child (the interpreter finds only the symbols of
compiled declarations), so this reads the field through `ChildLayout`, which depends on the
runtime's private object layout. `selftest` compares this with `Child.pid` on one process (leaking
that one). Whatever id this returns, `runProcess` takes nothing from it unless `/proc` shows that
id under the token of the call's own child (`watch`). Lean fixed `Child.pid` upstream
(leanprover/lean4#15653, first released in v4.37.0-rc1, which borrows the child); this function
and `ChildLayout` go when the toolchain reaches a release with that fix
(docs/project/upstream/lean-process-pid-leak.md). -/
@[implemented_by childPidUnsafe]
opaque childPid {cfg : IO.Process.StdioConfig} (child : @& IO.Process.Child cfg) : UInt32

/-- The counter behind `freshToken`, one for the whole harness process. -/
initialize tokenCounter : IO.Ref Nat ← IO.mkRef 0

/-- A number no earlier call in this process returned, whichever `Spawner` asks: the tokens and
link names of every spawner come from this one counter, so two spawners never give one token. -/
def freshToken : IO Nat := tokenCounter.modifyGet fun n => (n, n + 1)

/-- The names `runProcess` gives its children. Each child executes a symbolic link to its program
in `dir`, renamed to the child's token `child-N` (N from `freshToken`, so no two children this
process starts share a token, whichever spawner starts them) while the child runs, so the kernel
records the token as the child's name, and its zombie keeps it. A link is made once per program
path (`ln -s`) and kept idle between children (`idle`, by target path). -/
structure Spawner where
  dir : FilePath
  idle : IO.Ref (Std.HashMap String (List FilePath))

def Spawner.new (dir : FilePath) : IO Spawner := return ⟨dir, ← IO.mkRef {}⟩

/-- An idle link to `target`, or a new one. -/
def Spawner.take (s : Spawner) (target : FilePath) : IO FilePath := do
  let key := target.toString
  let idle ← s.idle.modifyGet fun m => match m.getD key [] with
    | l :: rest => (some l, m.insert key rest)
    | [] => (none, m)
  if let some l := idle then return l
  let link := s.dir / s!"link-{← freshToken}"
  let out ← IO.Process.output { cmd := "ln", args := #["-s", "--", key, link.toString] }
  unless out.exitCode == 0 do throw (IO.userError s!"ln -s {key} {link}: exit {out.exitCode}, {out.stderr.quote}")
  return link

def Spawner.give (s : Spawner) (target link : FilePath) : IO Unit :=
  s.idle.modify fun m => m.insert target.toString (link :: m.getD target.toString [])

/-- Send `name` (`KILL`, ...) to every target `kill` takes (`PID`, or `-PGID` for a group). -/
def signal (name : String) (targets : Array String) : IO Unit := do
  let kill ← IO.Process.spawn
    { cmd := "kill", args := #[s!"-{name}", "--"] ++ targets, stdin := .null, stdout := .null, stderr := .null }
  discard kill.wait

/-- Kill every process of the group `pgid`. -/
def killGroup (pgid : UInt32) : IO Unit := signal "KILL" #[s!"-{pgid}"]

/-- Watch `pid` (`watch`) until it ends under `token` or `deadline` passes, every read after the
first bound to the start time of the first; at the deadline, kill its group, but only if `/proc`
has shown it running under `token`, else refuse it. `started` receives the binding once the process
is seen running. Returns the zombie's raw wait status, or `none` at the deadline. `stat` is
`watch`'s. -/
def awaitEnding (self : UInt32) (forker token : String) (pid : UInt32) (deadline : Nat)
    (started : Binding → IO Unit) (stat : UInt32 → IO Stat := readStat) : IO (Option Nat) := do
  let mut delay := 1
  let mut running := false
  let mut start := none
  repeat
    let (s, seen) ← watch self forker token pid start stat
    start := some s
    match seen with
    | .ended status => return some status
    | .running => unless running do
        running := true
        started ⟨pid, s, token⟩
    | .starting => pure ()
    if (← IO.monoMsNow) > deadline then
      unless running do throw (IO.userError s!"process {pid}: not running under {token} by the deadline")
      killGroup pid
      return none
    IO.sleep delay.toUInt32
    delay := min (delay * 2) 20
  return none

/-- How long a refused call waits for its own child to end after `SIGTERM`, before `SIGKILL`. -/
def refusalGraceMs : Nat := 10000

/-- `runProcess` once its link is named `token`: start `named` and read how it ended. -/
def runChild (cmd : String) (named : FilePath) (token : String) (args : Array String) (cwd : FilePath)
    (timeoutMs : Nat) (started : Binding → IO Unit) (watched : UInt32 → IO UInt32) (graceMs : Nat) :
    IO Run := do
  -- The name the child has between `fork` and `execve`: that of this thread, which forks it.
  let forker := ((← IO.FS.readFile "/proc/thread-self/comm").dropEndWhile (· == '\n')).toString
  let child ← IO.Process.spawn
    { cmd := named.toString, args, cwd, stdin := .null, stdout := .piped, stderr := .piped, setsid := true }
  let read := childPid child
  let self ← IO.Process.getPID
  let out ← IO.asTask child.stdout.readBinToEnd .dedicated
  let err ← IO.asTask child.stderr.readBinToEnd .dedicated
  let deadline := (← IO.monoMsNow) + timeoutMs
  let seen ← (do
      let pid ← watched read
      return (pid, ← awaitEnding self forker token pid deadline started)).toBaseIO
  let (pid, wait) ← match seen with
    | .ok r => pure r
    | .error e =>
      -- A refused id: stop this call's own child, by the id the runtime holds (`read`; no other
      -- process has it while the child is unreaped), and reap it, so it neither stays a zombie nor
      -- is left running. Each signal goes to the child and to its group: before its `setsid` the
      -- child leads no group. (Lean 4.35's `Child.kill` is not used: it signals only the group of a
      -- `setsid` child, and with `SIGKILL`, although its documentation says `SIGTERM`.)
      signal "TERM" #[toString read, s!"-{read}"]
      let limit := (← IO.monoMsNow) + graceMs
      let mut reaped := false
      repeat
        if (← child.tryWait).isSome then
          reaped := true
          break
        if (← IO.monoMsNow) > limit then break
        IO.sleep 5
      if reaped then throw e
      signal "KILL" #[toString read, s!"-{read}"]
      discard child.wait
      throw (IO.userError s!"{e}; its own child did not end within {graceMs} ms of SIGTERM, so it was \
        sent SIGKILL and reaped")
  -- The zombie keeps the group's id from being reused while the stragglers are killed.
  let reaped ← child.wait
  let mut ending ← match wait with
    | none => pure .timedOut
    | some status => match Ending.ofWait? status with
      | some ending => pure ending
      | none => throw (IO.userError s!"{cmd}: /proc reported the wait status {status}, which no ending gives")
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
    unless ← drained () do return ⟨.timedOut, .empty, .empty, true, wait⟩
  return ⟨ending, ← IO.ofExcept out.get, ← IO.ofExcept err.get, heldOpen, wait⟩

/-- Run a process in its own session with a deadline, reading both pipes concurrently. `cmd` is
an absolute path or a name looked up on `PATH` (`onPath`); a relative path is refused. The child
executes `cmd` through a link named by its own token (`Spawner`), so its program sees that link's
path as `argv[0]`. Its ending is read from `/proc` (`watch`) under that token and the start time
first read, before it is reaped. `started` receives the binding once `/proc` shows the child
running under its token (the signal, pairing and binding controls use it). `watched` gives the id
to watch from the one `childPid` read; `run` passes it through, and the ownership controls
substitute another call's child. A call whose watched id does not show its token is refused; its
own child and the child's group are then sent `SIGTERM`, and, if the child has not ended `graceMs`
later (`refusalGraceMs` unless a control shortens it), `SIGKILL`, both by the id the runtime holds
(`childPid`, which no other process can have while the child is unreaped); in either case the call
reaps the child before it is refused. -/
def runProcess (spawner : Spawner) (cmd : String) (args : Array String) (cwd : FilePath)
    (timeoutMs : Nat) (started : Binding → IO Unit := fun _ => pure ())
    (watched : UInt32 → IO UInt32 := pure) (graceMs : Nat := refusalGraceMs) : IO Run := do
  let target ← if !cmd.contains '/' then onPath cmd
    else if (FilePath.mk cmd).isAbsolute then pure (FilePath.mk cmd)
    else throw (IO.userError s!"runProcess {cmd}: a relative path")
  let token := s!"child-{← freshToken}"
  -- The kernel keeps 15 bytes of a name (`TASK_COMM_LEN`).
  unless token.utf8ByteSize ≤ 15 do throw (IO.userError s!"token {token} is longer than 15 bytes")
  let link ← spawner.take target
  let named := spawner.dir / token
  IO.FS.rename link named
  tryFinally (runChild cmd named token args cwd timeoutMs started watched graceMs)
    (do IO.FS.rename named link; spawner.give target link)

/-! ## Observations and verdicts -/

/-- The staged builders (`stage`). -/
structure Config where
  concrete : FilePath
  unchecked : FilePath
  /-- The dynamic loader that runs both builders, and the one directory it maps libraries from. -/
  loader : FilePath
  libraryPath : FilePath
  /-- What names the processes `runProcess` starts (`Spawner`). -/
  spawner : Spawner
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

/-- What a log row records of one process (`Run`): how it ended, the raw wait status `/proc` showed
of its zombie (`Run.wait`), and the SHA-256 of its stdout and of its stderr. -/
structure RunTrace where
  ending : Ending
  heldOpen : Bool
  wait : Option Nat
  stdout : String
  stderr : String

/-- `CLASS:VALUE:WAIT:STDOUT:STDERR`: CLASS `exited`, `signaled`, `timeout`, `held-open` (a run whose
pipes were held open, which counts as timed out) or `missing`; VALUE the exit status or signal
(`-` for the others); WAIT the raw wait status or `-`; the two lowercase hexadecimal digests. -/
def RunTrace.render (t : RunTrace) : String :=
  let (cls, value) := match t.ending with
    | .exited n => ("exited", toString n)
    | .signaled s => ("signaled", toString s)
    | .timedOut => (if t.heldOpen then "held-open" else "timeout", "-")
    | .missing => ("missing", "-")
  s!"{cls}:{value}:{(t.wait.map toString).getD "-"}:{t.stdout}:{t.stderr}"

/-- Parse a trace in exactly its rendered form. Refused, besides another form: a digest that is not
64 lowercase hexadecimal digits; a wait status that no process ends with (`Ending.ofWait?`: 65536
or more, a core-dump flag without a signal, an exit status beside a signal, ...); an exit or signal
without a wait status, or with one that gives another ending; a `timeout` (the deadline passed
before an ending was read) or `missing` with a wait status; a `missing` image with output. -/
def RunTrace.parse? (s : String) : Option RunTrace := do
  let [cls, value, wait, out, err] := s.splitOn ":" | none
  let wait ← if wait == "-" then pure none else (wait.toNat?).map some
  let (ending, heldOpen) ← match cls with
    | "exited" => value.toNat?.map fun n => (Ending.exited n, false)
    | "signaled" => value.toNat?.map fun n => (Ending.signaled n, false)
    | "timeout" => some (Ending.timedOut, false)
    | "held-open" => some (Ending.timedOut, true)
    | "missing" => some (Ending.missing, false)
    | _ => none
  let empty ← Concrete.NativePolicy.hexDigest .empty
  unless Concrete.NativePolicy.validDigest out && Concrete.NativePolicy.validDigest err do none
  unless wait.all fun w => (Ending.ofWait? w).isSome do none
  let consistent := match ending, heldOpen with
    | .exited _, _ | .signaled _, _ => wait.bind Ending.ofWait? == some ending
    | .timedOut, false => wait.isNone
    | .timedOut, true => true
    | .missing, _ => wait.isNone && out == empty && err == empty
  unless consistent do none
  let t : RunTrace := ⟨ending, heldOpen, wait, out, err⟩
  unless t.render == s do none
  return t

/-- What a log row records of an observation: the build's trace and the bytes of its stderr (a
refusal is judged by its text, `judge`), whether it left an output directory, and each image's
trace. -/
structure ObservationTrace where
  build : RunTrace
  buildStderr : ByteArray
  outputExists : Bool
  images : List (String × RunTrace)

/-- `build=TRACE err=HEX`, then `out` if the build left an output directory, then `NAME=TRACE` for
each image, separated by single spaces; HEX is the build's stderr in lowercase hexadecimal
(`digestHex`), two digits a byte, empty when the build wrote none. -/
def ObservationTrace.render (o : ObservationTrace) : String :=
  " ".intercalate (s!"build={o.build.render}" :: s!"err={Concrete.NativePolicy.digestHex o.buildStderr}" ::
    (if o.outputExists then ["out"] else []) ++ o.images.map fun (name, t) => s!"{name}={t.render}")

/-- The bytes `digestHex` renders as `s`: an even number of lowercase hexadecimal digits. -/
def bytesOfHex? (s : String) : Option ByteArray := do
  let digit (c : Char) : Option Nat :=
    if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat)
    else if 'a' ≤ c && c ≤ 'f' then some (c.toNat - 'a'.toNat + 10)
    else none
  let digits ← s.toList.mapM digit
  unless digits.length % 2 == 0 do none
  let rec pairs : List Nat → ByteArray → ByteArray
    | hi :: lo :: rest, acc => pairs rest (acc.push (hi * 16 + lo).toUInt8)
    | _, acc => acc
  return pairs digits .empty

/-- Parse an observation trace in exactly its rendered form. Refused, besides another form or a
refused `RunTrace`: build stderr bytes whose SHA-256 is not the build trace's stderr digest; image
names other than none or exactly `backends` in order, images after a build that did not exit 0, and
none after one that did (`observe` runs both images exactly when the build exits 0). -/
def ObservationTrace.parse? (s : String) : Option ObservationTrace := do
  let first :: second :: rest := s.splitOn " " | none
  let build ← (first.dropPrefix? "build=").bind (RunTrace.parse? ·.toString)
  let buildStderr ← (second.dropPrefix? "err=").bind (bytesOfHex? ·.toString)
  unless Concrete.NativePolicy.hexDigest buildStderr == some build.stderr do none
  let (outputExists, rest) := match rest with
    | "out" :: rest => (true, rest)
    | rest => (false, rest)
  let images ← rest.mapM fun w => match w.splitOn "=" with
    | [name, t] => (RunTrace.parse? t).map (name, ·)
    | _ => none
  unless images.map (·.1) == (if build.ending == .exited 0 then backends else []) do none
  let o : ObservationTrace := ⟨build, buildStderr, outputExists, images⟩
  unless o.render == s do none
  return o

/-- The SHA-256 of `bytes`, in lowercase hexadecimal. -/
def digestOf (bytes : ByteArray) : Except String String :=
  match Concrete.NativePolicy.hexDigest bytes with
  | some d => .ok d
  | none => .error s!"{bytes.size} bytes exceed SHA-256's length bound"

def Run.trace (r : Run) : Except String RunTrace :=
  return ⟨r.ending, r.heldOpen, r.wait, ← digestOf r.stdout, ← digestOf r.stderr⟩

/-- The trace of an observation as its log line records it and a later reading of that line reads
it: built from the observation, rendered and parsed again (`ObservationTrace.parse?`), so `run`
judges exactly the trace that resume and `summary` judge again. Refused: an output beyond SHA-256's
length bound, or a trace that does not read back. -/
def Observation.trace (o : Observation) : Except String ObservationTrace := do
  let t : ObservationTrace := ⟨← o.build.trace, o.build.stderr, o.outputExists,
    ← o.images.mapM fun (name, r) => return (name, ← r.trace)⟩
  match ObservationTrace.parse? t.render with
  | some read => return read
  | none => throw s!"the observation's trace {t.render.quote} does not read back"

/-- The path every enumerated case is built at (`mainSourcePath`). -/
def casePath : String := "main.con"

/-- Build the program `source` at the relative `path` in `dir` with the builder of `route` and run both
images. An image the build did not write is `missing`, a finding rather than a harness failure. -/
def observeFile (cfg : Config) (dir : FilePath) (route : Route) (path : String) (source : ByteArray) :
    IO Observation := do
  if let some parent := (dir / path).parent then IO.FS.createDirAll parent
  IO.FS.writeBinFile (dir / path) source
  if ← (dir / "out").pathExists then IO.FS.removeDirAll (dir / "out")
  let build ← runProcess cfg.spawner cfg.loader.toString #["--library-path", cfg.libraryPath.toString,
    (cfg.builder route).toString, "build", path, "-o", "out"] dir cfg.buildTimeoutMs
  let mut images := []
  if build.ending == .exited 0 then
    for b in backends do
      let image := dir / "out" / s!"{b}.exe"
      let r ← if ← image.pathExists then runProcess cfg.spawner image.toString #[] dir cfg.imageTimeoutMs
        else pure { ending := .missing, stdout := .empty, stderr := .empty }
      images := images ++ [(b, r)]
  let outputExists ← (dir / "out").pathExists
  if outputExists then IO.FS.removeDirAll (dir / "out")
  return ⟨build, outputExists, images⟩

/-- `observeFile` on an enumerated case. -/
def observe (cfg : Config) (dir : FilePath) (c : Case) : IO Observation :=
  observeFile cfg dir c.route casePath c.program.text.toUTF8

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
def judgeImages (o : ObservationTrace) (ok : RunTrace → Bool) : Verdict :=
  if o.build.ending != .exited 0 || o.images.map Prod.fst != backends then .mismatch
  else if o.images.any fun (_, r) => r.ending != .timedOut && !ok r then .mismatch
  else if o.images.any fun (_, r) => r.ending == .timedOut then .timeout
  else .pass

/-- The verdict of a build that must stop before it writes any output: with `status`, no stdout, no
output directory, and a stderr that `ok` accepts. -/
def judgeStop (o : ObservationTrace) (status : Nat) (ok : String → Bool) : Verdict :=
  if o.build.ending == .timedOut then .timeout
  else if o.build.ending == .exited status && some o.build.stdout == Concrete.NativePolicy.hexDigest .empty &&
    !o.outputExists && ok (text o.buildStderr) then .pass
  else .mismatch

/-- Whether the line the compiler prints opens as a refusal at `stage` by `rule` at byte `start` does
(`Concrete.Refusal.renderIn`): `encoding` and `lex` cite the same rule and differ only
here. The rule, cited at the end of the line, tells apart the stages that open alike. The entry point's
own message is recognized by the rule's name, at whatever revision `rule` cites. -/
def opensAs (stage : Stage) (rule : String) (start : Nat) (line : String) : Bool :=
  let syntax_ := "SYNTAX: syntax error: "
  let encoding := s!"{syntax_}invalid source at byte "
  match stage with
  | .encoding => line.startsWith s!"{encoding}{start}: "
  | .lex | .parse => line.startsWith syntax_ && !line.startsWith encoding
  | .eligibility => line.startsWith "SLICE-0: not supported in slice 0: "
  | .surface =>
    line.startsWith (if rule.startsWith s!"{``ConcreteSpec.Core.Slice0Rules.EntryName}@" then
      "SLICE-0: expected the entry point 'main' " else "CORE-CHECK: checker refusal: ")
  | .core => line.startsWith "CORE-CHECK: checker refusal: "

/-- Compare one recorded observation of the program at `path` with the specification's answer. An image's output is compared
by its SHA-256 (`RunTrace`): no output is the digest of no bytes, and a trap line is the digest of
the expected bytes (an expectation beyond SHA-256's length bound matches nothing). A refusal is
judged by the build's stderr bytes, which the trace keeps: one line that opens as a refusal at the
expected stage (`opensAs`) and ends with the expected citation. -/
def judge (e : Expected) (o : ObservationTrace) (path : String := casePath) : Verdict :=
  if o.build.ending == .timedOut then .timeout else
  let empty := Concrete.NativePolicy.hexDigest .empty
  match e with
  | .gap _ => .gap
  | .exit n => judgeImages o fun r => r.ending == .exited n && some r.stdout == empty && some r.stderr == empty
  | .trap n bytes => judgeImages o fun r =>
    r.ending == .exited n && some r.stdout == empty && some r.stderr == Concrete.NativePolicy.hexDigest bytes
  | .refuse stage rule start stop line col =>
    let cite := s!" [rule {rule}, {path}:{line}:{col}, bytes {start}..{stop}]\n"
    judgeStop o 1 fun err => opensAs stage rule start err && err.endsWith cite && (err.splitOn "\n").length == 2

/-- The verdict of a case, from the specification's answer for it (or why there is none) and the
observation recorded of it (`none`: the harness could not observe it): `judge`, or `INFRA` without
an answer or an observation. `run` gives every line it writes this verdict, and resume and `summary`
give every line they read this verdict again (`Log.judged`); no recorded verdict is taken as it
stands. -/
def verdictOf (answer : Except String Expected) (trace? : Option ObservationTrace) : Verdict :=
  match answer, trace? with
  | .ok e, some t => judge e t
  | _, _ => .infra

/-! ## Identity of the binaries and toolchain under test -/

/-- What a recorded verdict was obtained with: the SHA-256 of each staged builder executable's
bytes, of the staged runtime closure (`runtimeDigest`: the dynamic loader and every library it maps
for the builders), and of the native tool policy file both builders run (`CONCRETE_NATIVE_POLICY`,
which pins every tool, runtime library and store path by digest; each builder checks the tools
against it before it uses them, `NativePolicy.verifyFiles`), and the native target
(`CONCRETE_NATIVE_TARGET`). -/
structure Identity where
  concrete : String
  unchecked : String
  runtime : String
  policy : String
  target : String
  deriving BEq

def Identity.components (i : Identity) : String :=
  s!"concrete={i.concrete} unchecked={i.unchecked} runtime={i.runtime} policy={i.policy} target={i.target}"

/-- The key every line of a log carries: the SHA-256 of the components. They are at most a few
hundred bytes, far below SHA-256's length bound, so `hexDigest` always answers. -/
def Identity.key (i : Identity) : String :=
  (Concrete.NativePolicy.hexDigest i.components.toUTF8).getD ""

/-- The line that declares an identity in a log. -/
def Identity.render (i : Identity) : String := s!"# identity {i.key} {i.components}"

/-- Parse a declaration: four lowercase SHA-256 digests, a supported target, and the key of
exactly those components, in exactly the rendered form. -/
def Identity.parse? (line : String) : Option Identity := do
  let ["#", "identity", _, c, u, r, p, t] := line.splitOn " " | none
  let some concrete := (c.dropPrefix? "concrete=").map (·.toString) | none
  let some unchecked := (u.dropPrefix? "unchecked=").map (·.toString) | none
  let some runtime := (r.dropPrefix? "runtime=").map (·.toString) | none
  let some policy := (p.dropPrefix? "policy=").map (·.toString) | none
  let some target := (t.dropPrefix? "target=").map (·.toString) | none
  let i : Identity := ⟨concrete, unchecked, runtime, policy, target⟩
  unless [concrete, unchecked, runtime, policy].all Concrete.NativePolicy.validDigest &&
    (Concrete.NativePolicy.Target.decode target).toOption.isSome && i.render == line do none
  return i

/-- The SHA-256 of a file's bytes, by coreutils' `sha256sum`: `lean --run` interprets
`NativePolicy.hexDigest`, which takes seconds per megabyte, and a builder is over 100 MB.
`selftest` checks that the two agree on the native tool policy file. -/
def fileDigest (path : FilePath) : IO String := do
  let out ← IO.Process.output { cmd := "sha256sum", args := #["--", path.toString] }
  let digest := (out.stdout.take 64).toString
  unless out.exitCode == 0 && Concrete.NativePolicy.validDigest digest && out.stdout == s!"{digest}  {path}\n" do
    throw (IO.userError s!"sha256sum {path}: exit {out.exitCode}, {out.stdout.quote}, {out.stderr.quote}")
  return digest

/-! ## The staged builders -/

/-- Where a run takes its builders from. -/
inductive Builders where
  /-- These two executables, with the runtime closure of the loader the native tool policy pins. -/
  | paths (concrete unchecked : FilePath)
  /-- A directory `bundle` wrote: both builders, their runtime closure and `manifest`. -/
  | bundle (dir : FilePath)

def requiredEnv (name : String) : IO String := do
  let some value ← IO.getEnv name
    | throw (IO.userError s!"{name} is missing; run the harness in the Nix development shell")
  return value

/-- The dynamic loader among the policy's runtime libraries: its one `ld-linux*` entry. -/
def policyLoader (p : Concrete.NativePolicy.Policy) : Except String Concrete.NativePolicy.Identity :=
  match p.runtimeLibraries.filter (·.path.fileName.any (·.startsWith "ld-linux")) with
  | #[l] => pure l
  | ls => throw s!"the native tool policy pins {ls.size} dynamic loaders (ld-linux*), not one"

/-- The libraries `loader` maps for `exe` when it searches `libraryPath` first, by `ld.so --list`:
each requested name with the file it resolved to. The vDSO maps no file. Refused: a library not
found, the interpreter resolved to a file other than `loader`, and any other line. -/
def mappedLibraries (loader exe libraryPath : FilePath) : IO (Array (String × FilePath)) := do
  let out ← IO.Process.output
    { cmd := loader.toString, args := #["--list", "--library-path", libraryPath.toString, exe.toString] }
  unless out.exitCode == 0 && out.stderr.isEmpty do
    throw (IO.userError s!"{loader} --list {exe}: exit {out.exitCode}, {out.stderr.quote}")
  let mut libs := #[]
  for line in out.stdout.splitOn "\n" do
    let line := line.trimAscii.toString
    if line.isEmpty then continue
    let malformed := IO.userError s!"{loader} --list {exe}: unexpected line {line.quote}"
    match line.splitOn " => " with
    | [vdso] => unless vdso.startsWith "linux-vdso.so.1 (" do throw malformed
    | [name, rest] =>
      let [path, _] := rest.splitOn " (" | throw malformed
      if name.startsWith "/" then
        unless path == loader.toString do throw malformed
      else
        unless !name.isEmpty && !name.contains '/' && name != "." && name != ".." do throw malformed
        libs := libs.push (name, FilePath.mk path)
    | _ => throw malformed
  return libs

/-- The digest of a runtime closure: the SHA-256 of its manifest lines (`DIGEST  NAME`, by name). -/
def manifestLines (files : Array (String × String)) : String :=
  (files.qsort (·.1 < ·.1)).foldl (fun s (name, digest) => s ++ s!"{digest}  {name}\n") ""

def runtimeDigest (files : Array (String × String)) : String :=
  (Concrete.NativePolicy.hexDigest (manifestLines files).toUTF8).getD ""

/-- The two builders' file names in a stage and a bundle; every other staged file is the runtime. -/
def builderNames : List String := ["concrete", "unchecked"]

/-- The writable directory of a stage that holds `runProcess`'s links (`Spawner`); no staged file has its name. -/
def spawnDir : String := "spawn"

/-- Builders copied to a private, read-only directory, with their identity. -/
structure Staged where
  /-- The private directory. -/
  root : FilePath
  /-- Its `build/bin`, which holds the files. -/
  dir : FilePath
  config : Config
  identity : Identity
  /-- Every staged file by name with its digest: both builders, the loader and its libraries. -/
  files : Array (String × String)

/-- The manifest of a stage: its identity declaration, then one `DIGEST  NAME` line per file. -/
def Staged.manifest (s : Staged) : String := s!"{s.identity.render}\n{manifestLines s.files}"

/-- The executables' directory of the stage `root`. -/
def stageBin (root : FilePath) : FilePath := root / "build" / "bin"

/-- Remove the stage `root` (its `build/bin` is read-only). `removeDirAll` removes the links to the
library and does not follow them. -/
def unstage (root : FilePath) : IO Unit := do
  IO.setAccessRights (stageBin root) { user := { read := true, write := true, execution := true } }
  IO.FS.removeDirAll root

/-- Link this workspace's library, and its packages' libraries, where an executable in
`stageBin root` looks for them (`Native.Library.searchPath`). -/
def linkLibrary (root : FilePath) : IO Unit := do
  for (target, link) in [(FilePath.mk ".lake" / "build" / "lib", root / "build" / "lib"),
      (FilePath.mk ".lake" / "packages", root / "packages")] do
    let target ← IO.FS.realPath target
    let out ← IO.Process.output { cmd := "ln", args := #["-s", "--", target.toString, link.toString] }
    unless out.exitCode == 0 do
      throw (IO.userError s!"ln -s {target} {link}: exit {out.exitCode}, {out.stderr.quote}")

/-- Copy `b`'s builders, the policy's dynamic loader and every library it maps for them into a
fresh private directory, with this workspace's library linked beside them (`linkLibrary`); make the
copies and their directory read-only, except an empty writable
subdirectory `spawnDir` for `runProcess`'s links; check that the loader maps every library from
that directory and is the policy's; hash the copies. A bundle must reproduce its
manifest exactly. -/
def stage (b : Builders) : IO Staged := do
  for v in ["LD_PRELOAD", "LD_AUDIT"] do
    if let some value ← IO.getEnv v then
      unless value.isEmpty do throw (IO.userError s!"{v} is set; the loader would map code the identity does not name")
  let policyPath ← requiredEnv "CONCRETE_NATIVE_POLICY"
  let target ← requiredEnv "CONCRETE_NATIVE_TARGET"
  let policy ← IO.ofExcept (Concrete.NativePolicy.decode
    (← IO.ofExcept (Concrete.NativePolicy.Target.decode target)) (← IO.FS.readFile policyPath))
  let pinned ← IO.ofExcept (policyLoader policy)
  let (some loaderName, some pinnedDir) := (pinned.path.fileName, pinned.path.parent)
    | throw (IO.userError s!"policy loader {pinned.path}")
  let (concrete, unchecked, loader, libraryPath) := match b with
    | .paths c u => (c, u, pinned.path, pinnedDir)
    | .bundle d => (d / "concrete", d / "unchecked", d / loaderName, d)
  let root ← IO.FS.createTempDir
  let dir := stageBin root
  IO.FS.createDirAll dir
  try
    linkLibrary root
    let copy (src : FilePath) (name : String) : IO Unit := do
      IO.FS.writeBinFile (dir / name) (← IO.FS.readBinFile src)
      IO.setAccessRights (dir / name) { user := { read := true, execution := true } }
    copy concrete "concrete"
    copy unchecked "unchecked"
    copy loader loaderName
    let mut libs : Std.HashMap String FilePath := {}
    for exe in builderNames do
      for (name, path) in ← mappedLibraries (dir / loaderName) (dir / exe) libraryPath do
        if builderNames.contains name || name == loaderName || name == "manifest" || name == spawnDir then
          throw (IO.userError s!"{exe} needs a library named {name}")
        if let some other := libs[name]? then
          unless other == path do throw (IO.userError s!"{name} resolves to {other} and to {path}")
        libs := libs.insert name path
    for (name, path) in libs do copy path name
    for exe in builderNames do
      for (name, path) in ← mappedLibraries (dir / loaderName) (dir / exe) dir do
        unless path == dir / name do
          throw (IO.userError s!"{exe}: the staged loader maps {name} from {path}, outside the stage")
    -- The one writable directory of the stage: the links `runProcess` starts its children through.
    IO.FS.createDir (dir / spawnDir)
    IO.setAccessRights dir { user := { read := true, execution := true } }
    let names : List String := builderNames ++ [loaderName] ++ libs.keys
    let files : Array (String × String) ← names.toArray.mapM fun (name : String) => do
      return (name, ← fileDigest (dir / name))
    let digestOf (name : String) : String := ((files.find? (·.1 == name)).map (·.2)).getD ""
    unless digestOf loaderName == pinned.digest do
      throw (IO.userError s!"{loader} is not the dynamic loader the native tool policy pins ({pinned.digest})")
    let identity : Identity := ⟨digestOf "concrete", digestOf "unchecked",
      runtimeDigest (files.filter (!builderNames.contains ·.1)), ← fileDigest policyPath, target⟩
    let config : Config :=
      { concrete := dir / "concrete", unchecked := dir / "unchecked", loader := dir / loaderName, libraryPath := dir,
        spawner := ← Spawner.new (dir / spawnDir) }
    let staged : Staged := ⟨root, dir, config, identity, files⟩
    if let .bundle d := b then
      let recorded ← IO.FS.readFile (d / "manifest")
      unless recorded == staged.manifest do
        throw (IO.userError s!"{d}: the staged builders differ from its manifest:\n{recorded}staged:\n{staged.manifest}")
    return staged
  catch e =>
    unstage root
    throw e

/-- Stage `b`, run `act` on the stage, and remove it. -/
def withStage {α : Type} (b : Builders) (act : Staged → IO α) : IO α := do
  let s ← stage b
  try act s finally unstage s.root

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
  bound : Space
  cases : Nat
  space : String
  index : Nat
  shards : Nat
  deriving BEq

def Header.render (h : Header) : String :=
  s!"# {h.version} {h.bound.render} cases={h.cases} space={h.space} shard={h.index}/{h.shards}"

/-- Parse a header in exactly its rendered form (no leading zeros), of a shard `I/N` with
`I < N`; so a header with no shards is refused. -/
def Header.parse? (line : String) : Option Header := do
  let ["#", name, v, bound, cases, space, shard] := line.splitOn " " | none
  let some bound := Space.parse? bound | none
  let some cases := (cases.dropPrefix? "cases=").bind (·.toString.toNat?) | none
  let some space := (space.dropPrefix? "space=").map (·.toString) | none
  let some shard := (shard.dropPrefix? "shard=").map (·.toString) | none
  let [i, n] := shard.splitOn "/" | none
  let (some i, some n) := (i.toNat?, n.toNat?) | none
  let h : Header := ⟨s!"{name} {v}", bound, cases, space, i, n⟩
  unless i < n && h.render == line do none
  return h

def Header.owns (h : Header) (id : Nat) : Bool := id < h.cases && id % h.shards == h.index

def Header.fileName (h : Header) : String := s!"shard-{h.index}-of-{h.shards}.tsv"

/-- One case line of a log. -/
structure Entry where
  /-- Its line number in its log (the header is line 1). -/
  lineNo : Nat
  verdict : Verdict
  expected : String
  /-- The observation it records (`none` on an `INFRA` line, which records `-`). -/
  trace : Option ObservationTrace
  line : String

/-- A shard log: its header, the identities it declares, and its case lines by identity. -/
structure Log where
  header : Header
  identities : Array Identity := #[]
  /-- Every case line with its id, in the order of the log, by identity key. -/
  rows : Std.HashMap String (Array (Nat × Entry)) := {}

/-- Parse a shard log of this harness's `version`. After the header, every line is an identity
declaration or a case line, `id, family, route, verdict, identity, expected, trace`, followed, when
the verdict is not `pass`, by the detail and the source (`lineFor`): seven fields on a `pass` line,
nine on any other. Refused: text without a final newline; a malformed or noncanonical header or
declaration; a header of another harness version (so every log written before `v6` is
refused before its lines are read); an identity declared twice; a
case line with another number of fields, an id with a leading zero, an unknown verdict, a trace that
`ObservationTrace.parse?` refuses (on an `INFRA` line the trace must be `-`, and on no other line
may it be), an id outside the shard or an identity not declared above it; and a second line for an
id whose earlier line under the same identity was final. The recorded verdicts are read, not
trusted: `Log.judged` judges every line again. -/
def parseLog (path text : String) : Except String Log := do
  unless text.endsWith "\n" do throw s!"{path}: no final newline"
  let lines := text.splitOn "\n"
  let some header := lines.head?.bind Header.parse? | throw s!"{path}: no header"
  unless header.version == version do
    throw s!"{path}: a {header.version} log; this harness reads only {version} logs, whose every line \
      records the observation it was judged on (each process's wait status and output digests). Lines \
      of earlier formats were judged by an observer that could take another child's ending as its \
      own, and their pass lines record nothing to tell; run the cases again into a fresh log directory"
  let mut log : Log := { header }
  -- The verdict of the last line of each id, by identity key.
  let mut last : Std.HashMap (String × Nat) Verdict := {}
  for l in lines.drop 1, lineNo in [2:lines.length + 1] do
    if l.isEmpty then continue
    if l.startsWith "#" then
      let some i := Identity.parse? l | throw s!"{path}: malformed identity line {l.quote}"
      if log.identities.any (·.key == i.key) then throw s!"{path}: identity {i.key} declared twice"
      log := { log with identities := log.identities.push i }
      continue
    let fields := l.splitOn "\t"
    let id :: _ :: _ :: v :: key :: e :: trace :: _ := fields | throw s!"{path}: malformed line {l.quote}"
    let (some n, some v) := (id.toNat?, Verdict.parse? v) | throw s!"{path}: malformed line {l.quote}"
    unless toString n == id && fields.length == (if v == .pass then 7 else 9) do
      throw s!"{path}: malformed line {l.quote}"
    let trace? := if v == .infra then none else ObservationTrace.parse? trace
    unless (if v == .infra then trace == "-" else trace?.isSome) do
      throw s!"{path}: id {n}: malformed observation {trace.quote} for verdict {v.render}"
    unless header.owns n do throw s!"{path}: id {n} is not in shard {header.index}/{header.shards}"
    unless log.identities.any (·.key == key) do
      throw s!"{path}: id {n} recorded under the undeclared identity {key.quote}"
    if let some prior := last[(key, n)]? then
      if prior.final then throw s!"{path}: id {n} recorded again after a final verdict"
    last := last.insert (key, n) v
    log := { log with rows := log.rows.insert key ((log.rows.getD key #[]).push (n, ⟨lineNo, v, e, trace?, l⟩)) }
  return log

def readLog (path : FilePath) : IO Log := do
  IO.ofExcept (parseLog path.toString (← IO.FS.readFile path))

/-- How the specification's answer for a case, or why the harness has none, is recorded. -/
def expectedText : Except String Expected → String
  | .ok e => e.render
  | .error why => s!"harness {why.quote}"

/-- Every line of `log` (the file `name`) recorded under `key`, judged again (`verdictOf`) on the
observation it records against the specification's current answer for its case (`answer`); returns
the last line of each id, with the verdict so judged. Refused, naming the file, the line and the id:
a line whose recorded expectation is not the current answer (`expectedText`), and a line whose
recorded verdict is not the verdict its recorded observation is judged now. Resume and `summary`
count a case only through this, so a case passes only if `judge` passes the observation its line
records. Lines of other identities are not judged. -/
def Log.judged (log : Log) (name key : String) (answer : Nat → Except String Expected) :
    Except String (Std.HashMap Nat Entry) := do
  let mut last : Std.HashMap Nat Entry := {}
  for (id, e) in log.rows.getD key #[] do
    let a := answer id
    let now := expectedText a
    unless e.expected == now do
      throw s!"{name}: line {e.lineNo} (id {id}) was recorded against {e.expected.quote}; the \
        specification now answers {now.quote}; use a fresh log directory"
    let v := verdictOf a e.trace
    unless v == e.verdict do
      throw s!"{name}: line {e.lineNo} (id {id}) records {e.verdict.render}, but the observation it \
        records is judged {v.render} against {now.quote}"
    last := last.insert id { e with verdict := v }
  return last

/-- How many lines were recorded under identities other than `key`. -/
def Log.discarded (log : Log) (key : String) : Nat :=
  log.rows.fold (fun n k r => if k == key then n else n + r.size) 0

/-- Open the log `header` names in `dir` for `identity`: write the header if there is no log,
refuse a log with another header, and declare `identity` unless the log already does. -/
def openLog (dir : FilePath) (header : Header) (identity : Identity) : IO Log := do
  let path := dir / header.fileName
  unless ← path.pathExists do IO.FS.writeFile path (header.render ++ "\n")
  let log ← readLog path
  unless log.header == header do
    throw (IO.userError s!"{path} was written by another enumeration or harness: {log.header.render}")
  if log.identities.any (·.key == identity.key) then return log
  let h ← IO.FS.Handle.mk path .append
  h.putStrLn identity.render
  h.flush
  return { log with identities := log.identities.push identity }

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

/-- The options of a subcommand that takes the options `names`: pairs `--name value`. Refused: an
argument that is not one of `names`, a name given twice, and a name whose value is missing (the
arguments end, or the next one starts with `--`). -/
def parseOptions (names : List String) : List String → Except String (List (String × String))
  | [] => return []
  | name :: rest => do
    unless names.contains name do throw s!"unexpected argument {name.quote}; the options are {names}"
    let value :: rest := rest | throw s!"{name} has no value"
    if value.startsWith "--" then throw s!"{name} has no value before {value}"
    let more ← parseOptions names rest
    if (more.lookup name).isSome then throw s!"{name} is given twice"
    return (name, value) :: more

/-- The natural number `name` gives, in the form Lean prints it, or `default` without that option. -/
def natOption (opts : List (String × String)) (name : String) (default : Nat) : Except String Nat :=
  match opts.lookup name with
  | none => return default
  | some v => match v.toNat? with
    | some n => if toString n == v then return n else throw s!"{name} expects a natural number, got {v}"
    | none => throw s!"{name} expects a natural number, got {v}"

def spaceOptions : List String := ["--tokens", "--atoms"]

/-- The space the options name: `--tokens N` (the grammar's programs) or `--atoms N` (the
hand-chosen families, the default, at 4). -/
def spaceOf (opts : List (String × String)) : Except String Space := do
  if (opts.lookup "--tokens").isSome then
    if (opts.lookup "--atoms").isSome then throw "--tokens excludes --atoms"
    return .grammar (← natOption opts "--tokens" 0)
  return .families (← natOption opts "--atoms" 4)

/-- The generated project of the unchecked builder, relative to the repository root. -/
def uncheckedProject : FilePath := ".lake" / "slice0-exhaustive-unchecked"

def existingPath (path : FilePath) (hint : String) : IO FilePath := do
  unless ← path.pathExists do throw (IO.userError s!"nothing at {path}; {hint}")
  IO.FS.realPath path

def builderOptions : List String := ["--concrete", "--unchecked"]

/-- The builders the options name: `--builders DIR`, or else `--concrete` and `--unchecked`
(by default this workspace's builds). -/
def buildersOf (opts : List (String × String)) : IO Builders := do
  if let some dir := opts.lookup "--builders" then
    if (opts.lookup "--concrete").isSome || (opts.lookup "--unchecked").isSome then
      throw (IO.userError "--builders excludes --concrete and --unchecked")
    return .bundle (← existingPath dir "run the `bundle` subcommand")
  let concrete ← existingPath ((opts.lookup "--concrete").getD ".lake/build/bin/concrete")
    "run `lake build concrete`"
  let unchecked ← existingPath ((opts.lookup "--unchecked").getD
    (uncheckedProject / ".lake" / "build" / "bin" / "slice0-exhaustive-unchecked").toString)
    "run the `prepare` subcommand"
  return .paths concrete unchecked

/-! ## Subcommands -/

def count (args : List String) : IO UInt32 := do
  let bound ← IO.ofExcept (do spaceOf (← parseOptions spaceOptions args))
  let cases := bound.cases
  let mut classes : Std.HashMap (String × Char × String) Nat := {}
  let mut failures := 0
  for c in cases do
    let cls := match expect c with
      | .ok (.exit _) => "exit"
      | .ok (.trap ..) => "trap"
      | .ok (.refuse _ rule ..) => s!"refuse {rule}"
      | .ok (.gap why) => s!"gap {why}"
      | .error e => s!"harness error {e}"
    if cls.startsWith "harness" || cls.startsWith "gap" then failures := failures + 1
    let key := (c.route.render, c.program.family, cls)
    classes := classes.insert key (classes.getD key 0 + 1)
  IO.println s!"{version} {bound.render} cases={cases.size} space={hex (spaceHash cases)}"
  for route in [Route.checked, .unchecked] do
    for fam in bound.familyNames do
      let n := (cases.filter fun c => c.route == route && c.program.family == fam).size
      IO.println s!"{route.render} family {fam}: {n}"
      let rows := (classes.toList.filter fun ((r, f, _), _) => r == route.render && f == fam).toArray.qsort
        (·.1.2.2 < ·.1.2.2)
      for ((_, _, cls), n) in rows do IO.println s!"  {n}\t{cls}"
  if failures > 0 then IO.println s!"{failures} cases without a comparable answer"
  return if failures == 0 then 0 else 1

def showCase (args : List String) : IO UInt32 := do
  let some id := (args.head?.bind String.toNat?) | throw (IO.userError "show expects an id")
  let cases := (← IO.ofExcept (do spaceOf (← parseOptions spaceOptions (args.drop 1)))).cases
  let some c := cases[id]? | throw (IO.userError s!"no case {id} (of {cases.size})")
  IO.print c.program.text
  IO.println s!"-- family {c.program.family}, {c.route.render} route; expected: \
    {match expect c with | .ok e => e.render | .error e => s!"harness error {e}"}"
  return 0

/-- Write the unchecked builder's project, which requires the workspace `root`, to `dir`. -/
def writeProject (root dir : FilePath) : IO Unit := do
  IO.FS.createDirAll dir
  -- Lake reads a dependency's directory from the manifest when there is one, whatever the lakefile says:
  -- in a copied `.lake` it names the checkout the copy was made from, whose compiler would be built.
  let manifest := dir / "lake-manifest.json"
  if ← manifest.pathExists then IO.FS.removeFile manifest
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

/-- Write the unchecked builder's project (`writeProject`) and build its executable with `lake`. -/
def prepare (args : List String) : IO UInt32 := do
  discard (IO.ofExcept (parseOptions [] args))
  let root ← IO.FS.realPath "."
  let dir := root / uncheckedProject
  writeProject root dir
  let lake ← IO.Process.spawn { cmd := "lake", args := #["-d", dir.toString, "build"] }
  let status ← lake.wait
  IO.println s!"prepare: {dir / ".lake" / "build" / "bin" / "slice0-exhaustive-unchecked"} (lake exit {status})"
  return status

/-- Every line records its observation (`ObservationTrace`; `-` on an `INFRA` line, which has
none); a line whose verdict is not `pass` adds `detail` (the observation's `render`, or the error)
and the source text. -/
def lineFor (id : Nat) (c : Case) (v : Verdict) (key e trace detail : String) : String :=
  let common := s!"{id}\t{c.program.family}\t{c.route.render}\t{v.render}\t{key}\t{e}\t{trace}"
  if v == .pass then common else s!"{common}\t{detail}\t{c.program.text.quote}"

/-- What the workers of one `runShard` share, behind one mutex: the shard's log, the next unclaimed
position in the cases to run, and the first `INFRA` line written. A worker claims a position and
writes a line only while it holds the mutex, and sets `infra` in the section that writes that line;
a claim is refused once `infra` is set. So no case is claimed after the first `INFRA` line is
written, and `infra` is the first `INFRA` line this run wrote to the log. -/
structure Ledger where
  log : IO.FS.Handle
  next : Nat := 0
  infra : Option String := none

/-- Where `selftest` observes and schedules the workers of `runShard`. Each hook runs in the worker
that reached it, outside the `Ledger` mutex. -/
structure Hooks where
  /-- Worker `k` tried to claim a case and got this position (`none`: refused). -/
  claimed : Nat → Option Nat → IO Unit := fun _ _ => pure ()
  /-- Worker `k` left the critical section that wrote the line of case `id`; it has done nothing
  since. -/
  recorded : Nat → Nat → IO Unit := fun _ _ => pure ()

/-- What one `run` of a shard did. -/
structure Outcome where
  header : Header
  identity : Identity
  /-- The ids of the shard. -/
  ids : Array Nat
  /-- Lines recorded under other identities, which this run did not count. -/
  discarded : Nat
  /-- How many cases it had to run, and how many it ran. -/
  todo : Nat
  ran : Nat
  elapsedMs : Nat
  standing : Standing
  /-- The first `INFRA` line this run wrote, after which it took no new case. -/
  infra : Option String

/-- Stage `builders` (`stage`) and run the cases of shard `index/shards` that have no final line
under the stage's identity, appending to the shard's log in `logDir`. Lines of other identities are
not counted, so a changed binary, runtime closure or toolchain runs every case again. Refused, before
anything is staged or written: a shard that holds no case, since running none of them would count as
every case passing. `hooks` observe and schedule the workers (`Hooks`; `run` passes none). -/
def runShard (builders : Builders) (bound : Space) (index shards jobs seconds : Nat) (logDir : FilePath)
    (work? : Option FilePath) (hooks : Hooks := {}) : IO Outcome := do
  unless index < shards do throw (IO.userError "--shard I/N needs I < N")
  let cases := bound.cases
  let header : Header := ⟨version, bound, cases.size, hex (spaceHash cases), index, shards⟩
  let ids := (List.range cases.size).filter header.owns |>.toArray
  if ids.isEmpty then
    throw (IO.userError s!"shard {index}/{shards} of {bound.render} holds none of its {cases.size} cases; \
      a run of no case qualifies nothing")
  withStage builders fun staged => do
  let cfg := staged.config
  let identity := staged.identity
  IO.FS.createDirAll logDir
  let path := logDir / header.fileName
  let log ← openLog logDir header identity
  let discarded := log.discarded identity.key
  -- The specification's answer for every id of the shard.
  let mut expected : Std.HashMap Nat (Except String Expected) := {}
  for id in ids do
    let some c := cases[id]? | continue
    expected := expected.insert id (expect c)
  -- Every line of this identity judged again against those answers, before the run and after it.
  let answerOf := fun id => expected.getD id (.error "no case of the shard")
  let prior ← IO.ofExcept (log.judged path.toString identity.key answerOf)
  let todo := ids.filter fun id => !(prior[id]?.any (·.verdict.final))
  let work ← match work? with
    | some w => do IO.FS.createDirAll w; IO.FS.realPath w
    | none => IO.FS.createTempDir
  let ledger ← Std.Mutex.new ({ log := ← IO.FS.Handle.mk path .append } : Ledger)
  let start ← IO.monoMsNow
  let deadline := if seconds == 0 then none else some (start + seconds * 1000)
  IO.eprintln s!"{header.render}: {identity.render}"
  if discarded > 0 then
    IO.eprintln s!"{path}: discarded {discarded} lines recorded under other identities"
  IO.eprintln s!"{header.render}: {todo.size} to run ({ids.size - todo.size} already final), {jobs} jobs, work {work}"
  let worker (k : Nat) : IO Unit := do
    let dir := work / s!"job{k}"
    IO.FS.createDirAll dir
    repeat
      if let some d := deadline then
        if (← IO.monoMsNow) ≥ d then break
      let claim ← ledger.atomically do
        let l ← get
        if l.infra.isSome then return none
        set { l with next := l.next + 1 }
        return some l.next
      hooks.claimed k claim
      let some slot := claim | break
      let some id := todo[slot]? | break
      let some c := cases[id]? | break
      let answer := expected.getD id (.error "no expectation")
      let e := expectedText answer
      let (trace?, detail) ← match answer with
        | .error _ => pure (none, "-")
        | .ok _ => do
          try
            let o ← observe cfg dir c
            pure (some (← IO.ofExcept o.trace), o.render)
          catch err => pure (none, (toString err).quote)
      let verdict := verdictOf answer trace?
      let trace := (trace?.map (·.render)).getD "-"
      let line := lineFor id c verdict identity.key e trace detail
      ledger.atomically do
        let l ← get
        l.log.putStrLn line
        l.log.flush
        if verdict == .infra && l.infra.isNone then set { l with infra := some line }
      hooks.recorded k id
  let tasks ← (List.range (max jobs 1)).mapM fun k => IO.asTask (worker k) .dedicated
  for t in tasks do IO.ofExcept t.get
  let elapsedMs := (← IO.monoMsNow) - start
  if work?.isNone then IO.FS.removeDirAll work
  -- The shard's standing is that of its log as resume reads it: every line of this identity judged
  -- again, those this run wrote included.
  let final ← IO.ofExcept ((← readLog path).judged path.toString identity.key answerOf)
  let standing := ids.foldl (fun (s : Standing) id => s.add id final) {}
  let l ← ledger.atomically get
  return ⟨header, identity, ids, discarded, todo.size, min l.next todo.size, elapsedMs, standing, l.infra⟩

def run (args : List String) : IO UInt32 := do
  let opts ← IO.ofExcept (parseOptions (["--shard", "--log", "--jobs", "--seconds", "--builders", "--work"] ++
    spaceOptions ++ builderOptions) args)
  let some shard := opts.lookup "--shard" | throw (IO.userError "run needs --shard I/N")
  let some log := opts.lookup "--log" | throw (IO.userError "run needs --log DIR")
  let (index, shards) ← match shard.splitOn "/" with
    | [i, n] => match i.toNat?, n.toNat? with
      | some i, some n => pure (i, n)
      | _, _ => throw (IO.userError "--shard I/N")
    | _ => throw (IO.userError "--shard I/N")
  let o ← runShard (← buildersOf opts) (← IO.ofExcept (spaceOf opts)) index shards
    (← IO.ofExcept (natOption opts "--jobs" 1)) (← IO.ofExcept (natOption opts "--seconds" 0)) log ((opts.lookup "--work").map FilePath.mk)
  let perSecond := if o.elapsedMs == 0 then 0 else o.ran * 1000000 / o.elapsedMs
  IO.println s!"{o.header.render}: ran {o.ran} of {o.todo} in {o.elapsedMs / 1000}.{(o.elapsedMs % 1000) / 100} s, \
    {perSecond / 1000}.{(perSecond % 1000) / 10} cases/s; the shard now stands at"
  o.standing.print
  if let some line := o.infra then
    IO.eprintln s!"{o.header.render}: stopped at the first INFRA verdict after {o.ran} of {o.todo} cases: \
      the harness could not run a case, so this run does not qualify the shard. Repair the cause and run \
      again; the INFRA case and the cases not run are retried.\n{line}"
  return o.standing.status

/-- A merged summary of one directory's shard logs. -/
structure Report where
  header : Header
  identity : Identity
  /-- One line per shard: how many of its cases have a line under `identity`. -/
  shards : Array String
  /-- Lines recorded under other identities, not counted. -/
  discarded : Nat
  standing : Standing

/-- Merge shard logs, each with its file name, as `parseLog` read them (which refuses a log of
another harness version). Refused: no log; a log whose file name is not its shard's; headers that
differ in anything but the shard index; an enumeration with no case; a case count or space hash other than the current
enumeration's; two logs of one shard (a directory cannot hold two files of one name, so only a
caller that passes a list can reach this); a missing shard; no single identity to count (`key?`
chooses one; without it, the one identity with lines, or with no lines anywhere, the one declared
identity); and a line of that identity that `Log.judged` refuses: one whose recorded expectation is
not the specification's current answer for its case (`expect`, the oracle `run` uses), or whose
recorded verdict is not the verdict its recorded observation is judged now. Every case is counted
by the verdict so judged. Lines of other identities are neither judged nor counted. -/
def summarize (logs : Array (String × Log)) (key? : Option String) : Except String Report := do
  let some (_, first) := logs[0]? | throw "no shard log"
  let f := first.header
  let mut byIndex : Std.HashMap Nat (String × Log) := {}
  for (name, log) in logs do
    let h := log.header
    unless name == h.fileName do throw s!"{name} holds shard {h.index}/{h.shards}"
    unless { h with index := 0 } == { f with index := 0 } do
      throw s!"{name}: header {h.render} disagrees with {f.render}"
    if let some (other, _) := byIndex[h.index]? then throw s!"{name} and {other} both hold shard {h.index}"
    byIndex := byIndex.insert h.index (name, log)
  let cases := f.bound.cases
  if cases.isEmpty then throw s!"the enumeration at {f.bound.render} has no case; its logs qualify nothing"
  unless f.cases == cases.size do
    throw s!"the logs count {f.cases} cases; the enumeration at {f.bound.render} has {cases.size}"
  unless f.space == hex (spaceHash cases) do
    throw s!"the logs were written by another enumeration than the current one at {f.bound.render}"
  let missing := (List.range f.shards).filter (!byIndex.contains ·)
  unless missing.isEmpty do
    throw s!"{missing.length} of {f.shards} shard logs are missing, the first shard-{missing.head!}-of-{f.shards}.tsv"
  -- The identities, one per key, with their line counts over every log.
  let mut declared : Std.HashMap String Identity := {}
  let mut lines : Std.HashMap String Nat := {}
  for (_, log) in logs do
    for i in log.identities do declared := declared.insert i.key i
    for (k, rows) in log.rows.toList do lines := lines.insert k (lines.getD k 0 + rows.size)
  let key ← match key? with
    | some k => pure k
    | none => match (if lines.isEmpty then declared.keys else lines.keys) with
      | [k] => pure k
      | ks => throw s!"{ks.length} identities to choose from (--identity KEY): \
          {ks.map fun k => s!"{k} with {lines.getD k 0} lines"}"
  let some identity := declared[key]? | throw s!"no log declares the identity {key}"
  let answer := fun id => match cases[id]? with
    | some c => expect c
    | none => .error "no case of the enumeration"
  let mut entries : Std.HashMap Nat (Std.HashMap Nat Entry) := {}
  for (i, (name, log)) in byIndex.toList do entries := entries.insert i (← log.judged name key answer)
  let mut standing : Standing := {}
  let mut owned : Std.HashMap Nat Nat := {}
  for id in [0:cases.size] do
    let i := id % f.shards
    let name := ({ f with index := i }).fileName
    let shard := entries.getD i {}
    owned := owned.insert i (owned.getD i 0 + 1)
    standing := standing.add id shard s!"{name}\t"
  let shards := (List.range f.shards).toArray.map fun i =>
    s!"{({ f with index := i }).fileName}: {(entries.getD i {}).size} of {owned.getD i 0} cases recorded"
  let discarded := logs.foldl (fun n (_, log) => n + log.discarded identity.key) 0
  return ⟨f, identity, shards, discarded, standing⟩

/-- Every shard log (`*.tsv`) of a directory, with its file name. -/
def readLogs (dir : FilePath) : IO (Array (String × Log)) := do
  let mut logs := #[]
  for entry in ← dir.readDir do
    if entry.fileName.endsWith ".tsv" then logs := logs.push (entry.fileName, ← readLog entry.path)
  return logs

/-- Stage the builders the arguments name and write them, their runtime closure and the stage's
manifest to `--out DIR` (which must not exist), then check that `DIR` stages to the same manifest. -/
def bundle (args : List String) : IO UInt32 := do
  let opts ← IO.ofExcept (parseOptions ("--out" :: "--builders" :: builderOptions) args)
  let some out := opts.lookup "--out" | throw (IO.userError "bundle needs --out DIR")
  let out : FilePath := out
  if ← out.pathExists then throw (IO.userError s!"{out} exists; bundle writes a fresh directory")
  let manifest ← withStage (← buildersOf opts) fun s => do
    IO.FS.createDirAll out
    for (name, _) in s.files do IO.FS.writeBinFile (out / name) (← IO.FS.readBinFile (s.dir / name))
    IO.FS.writeFile (out / "manifest") s.manifest
    return s.manifest
  let again ← withStage (.bundle out) fun s => pure s.manifest
  unless again == manifest do throw (IO.userError s!"{out} does not stage to its manifest")
  IO.print manifest
  return 0

def summary (args : List String) : IO UInt32 := do
  let some dir := args.head? | throw (IO.userError "summary expects a log directory")
  let opts ← IO.ofExcept (parseOptions ["--identity"] (args.drop 1))
  let r ← IO.ofExcept (summarize (← readLogs dir) (opts.lookup "--identity"))
  for s in r.shards do IO.println s
  IO.println r.identity.render
  if r.discarded > 0 then IO.println s!"discarded {r.discarded} lines recorded under other identities"
  IO.println s!"# {r.header.version} {r.header.bound.render} cases={r.header.cases} space={r.header.space} shards={r.header.shards}"
  r.standing.print
  return r.standing.status

/-- The stand-in image of `selftest`'s process controls, run by `lean --run`: it writes the file
named by its first argument to stderr, waits until the file named by its second exists, and then
exits with the status its third argument gives or, for a signal name, sends itself that signal. -/
def imageSource : String := r#"def main (args : List String) : IO UInt32 := do
  let [text, barrier, ending] := args | return 2
  let err ← IO.getStderr
  err.write (← IO.FS.readBinFile text)
  err.flush
  while !(← System.FilePath.pathExists barrier) do IO.sleep 1
  match ending.toNat? with
  | some n => return n.toUInt32
  | none =>
    let kill ← IO.Process.spawn { cmd := "kill", args := #["-" ++ ending, toString (← IO.Process.getPID)] }
    discard kill.wait
    IO.sleep 60000
    return 3
"#

/-- Positive and negative controls through the same route as `run`: the specification's answers
for five cases, their real observations judged on their traces as `run` judges them, planted wrong
answers on the expectation side, planted faults on the observation side (each one field of a real
observation changed), the process endings `runProcess` must tell apart (a stand-in image that writes
the trap line and exits 134 or dies by SIGABRT, alone and two at once), a process id that is another
call's child (with one spawner and with two), `awaitEnding` under a later start time after its first
read, a builder that renames itself, a refused child that ignores SIGTERM, no child process left
after the refused calls, and a build that exits 0 without images; the
enumeration's distinct source texts; the arguments that name a space, refused when one is repeated,
unknown or without a value; a space and a shard with no case, which `count` counts and `run` and
`summary` refuse; a copied Lake manifest, which `writeProject` removes; through `stage` and `runShard`: resume under an unchanged and
a changed binary, a builder replaced at its path mid-run, a bundle's round trip, a tampered bundle
and a forged loader; and through `summarize`, on a fixture with two identities of different
coverage and conflicting verdicts: identity selection, a changed recorded expectation, and missing,
duplicate, miscounted and empty shard layouts, planted faults in a real `pass` line's trace (impossible
wait statuses among them) beside possible ones, a `v4` log, which resume and `summary` refuse, and a
real `pass` line of a trapping case whose llvm ending is changed to a SIGABRT death, which both
refuse by judging it again; through `runShard` again: a run stops at its first
`INFRA` line, two workers that both claimed a case and failed (the interleaving forced through
`Hooks`) claim no case after the first `INFRA` line and the run names that line, and every case at
atoms 3 (32,790, one process each) runs under a soft limit of 256 open descriptors without the count
of open descriptors growing. -/
def selftest (args : List String) : IO UInt32 := do
  let .paths concrete unchecked ← buildersOf (← IO.ofExcept (parseOptions builderOptions args))
    | throw (IO.userError "selftest takes --concrete and --unchecked")
  let sources := Builders.paths concrete unchecked
  withStage sources fun staged => do
  let cfg := staged.config
  let program (rhs : List String) : Program := ⟨'A', (header ++ ret rhs ++ ["}"]).toArray⟩
  let accepted := program ["20", "+", "22"]
  let overflow := program ["200", "+", "100"]
  let unbound := program ["x"]
  let work ← IO.FS.createTempDir
  let failures ← IO.mkRef 0
  let check (label : String) (ok : Bool) : IO Unit := do
    IO.println s!"  {if ok then "ok  " else "FAIL"} {label}"
    unless ok do failures.modify (· + 1)
  let additionFits := ruleText ⟨``ConcreteSpec.Core.Slice0Rules.AdditionFits, 1⟩
  let localBound := ruleText ⟨``ConcreteSpec.Core.Slice0Rules.LocalBound, 1⟩
  let trapBytes := "concrete: trap: overflow at main.con:2:16 (site 0)\n".toUTF8
  -- The specification's answers, against literals. No open question of the fixture inventory
  -- (docs/grammar/slice0-fixtures.json, `pending_rulings`) can change one of them.
  let ea ← IO.ofExcept (expect ⟨.checked, accepted⟩)
  let er ← IO.ofExcept (expect ⟨.checked, overflow⟩)
  let eu ← IO.ofExcept (expect ⟨.unchecked, accepted⟩)
  let et ← IO.ofExcept (expect ⟨.unchecked, overflow⟩)
  let ex ← IO.ofExcept (expect ⟨.unchecked, unbound⟩)
  check s!"spec, checked: return 20 + 22 → {ea.render}" (ea == .exit 42)
  check s!"spec, checked: return 200 + 100 → {er.render}" (er == .refuse .core additionFits 35 36 2 16)
  check s!"spec, unchecked: return 20 + 22 → {eu.render}" (eu == .exit 42)
  check s!"spec, unchecked: return 200 + 100 → {et.render}" (et == .trap 134 trapBytes)
  check s!"spec, unchecked: return x → {ex.render}" (ex == .refuse .surface localBound 31 32 2 12)
  -- An observation's verdict as `run` gives it: `judge` on its trace as a log line records it
  -- (`Observation.trace`); `none` when it has no such trace.
  let judged (e : Expected) (o : Observation) : Option Verdict := o.trace.toOption.map (judge e)
  let shown : Option Verdict → String
    | some v => v.render
    | none => "refused as a trace"
  -- Real observations, each the specification's answer.
  let oa ← observe cfg work ⟨.checked, accepted⟩
  let or_ ← observe cfg work ⟨.checked, overflow⟩
  let ou ← observe cfg work ⟨.unchecked, accepted⟩
  let ot ← observe cfg work ⟨.unchecked, overflow⟩
  let ox ← observe cfg work ⟨.unchecked, unbound⟩
  for (e, o) in [(ea, oa), (er, or_), (eu, ou), (et, ot), (ex, ox)] do
    check s!"observed {o.render} matches {e.render}" (judged e o == some .pass)
  -- Planted wrong answers on the expectation side.
  for (label, planted, o) in [("exit 43 for the accepted program", Expected.exit 43, oa),
      ("a refusal for the accepted program", .refuse .core additionFits 35 36 2 16, oa),
      ("another byte range for the refused program", .refuse .core additionFits 31 34 2 16, or_),
      ("another column for the refused program", .refuse .core additionFits 35 36 2 17, or_),
      ("another line for the refused program", .refuse .core additionFits 35 36 1 16, or_),
      ("another rule for the refused program", .refuse .core localBound 35 36 2 16, or_),
      ("another stage alone for the refused program", .refuse .eligibility additionFits 35 36 2 16, or_),
      ("exit 44 for the refused program", .exit 44, or_),
      ("exit 134 for the trapping program", .exit 134, ot),
      ("another trap line for the trapping program",
        .trap 134 "concrete: trap: overflow at main.con:2:12 (site 0)\n".toUTF8, ot),
      ("another site number alone for the trapping program",
        .trap 134 "concrete: trap: overflow at main.con:2:16 (site 1)\n".toUTF8, ot),
      ("trap status 135 for the trapping program", .trap 135 trapBytes, ot)] do
    check s!"planted expectation: {label} is a mismatch" (judged planted o == some .mismatch)
  -- The entry point's message is recognized at any revision of its rule, and for no other rule.
  let entryLine := "SLICE-0: expected the entry point 'main' at byte 3"
  for rev in [1, 2] do
    let entryName := ruleText ⟨``ConcreteSpec.Core.Slice0Rules.EntryName, rev⟩
    check s!"the entry point's message opens a refusal by {entryName}" (opensAs .surface entryName 3 entryLine)
  check s!"the entry point's message opens no refusal by {localBound}" (!opensAs .surface localBound 3 entryLine)
  -- Planted faults on the observation side: one field of a real observation changed (an ending
  -- with the wait status that gives it, `none` where no status is read).
  let setImage (o : Observation) (b : String) (f : Run → Run) : Observation :=
    { o with images := o.images.map fun (n, r) => (n, if n == b then f r else r) }
  let ended (e : Ending) (r : Run) : Run :=
    { r with ending := e, wait := match e with | .exited n => some (n * 256) | .signaled s => some s | _ => none }
  let x := "x".toUTF8
  let faults : List (String × Expected × Observation × Option Verdict) := [
    ("the llvm image not run", ea, { oa with images := oa.images.filter (·.1 != "llvm") }, none),
    ("the lcb image not run", et, { ot with images := ot.images.filter (·.1 != "lcb") }, none),
    ("the llvm image exits 43", ea, setImage oa "llvm" (ended (.exited 43)), some .mismatch),
    ("the lcb image writes stdout on exit", ea, setImage oa "lcb" ({ · with stdout := x }), some .mismatch),
    ("the lcb image writes stderr on exit", ea, setImage oa "lcb" ({ · with stderr := x }), some .mismatch),
    ("the llvm image missing", ea, setImage oa "llvm" (ended .missing), some .mismatch),
    ("the lcb image killed by SIGABRT with the trap line", et, setImage ot "lcb" (ended (.signaled 6)), some .mismatch),
    ("the llvm image exits 135 with the trap line", et, setImage ot "llvm" (ended (.exited 135)), some .mismatch),
    ("the llvm image writes stdout on a trap", et, setImage ot "llvm" ({ · with stdout := x }), some .mismatch),
    ("the lcb trap line with one byte changed", et,
      setImage ot "lcb" fun r => { r with stderr := r.stderr.set! 0 (r.stderr.get! 0 + 1) }, some .mismatch),
    ("the refusal exits 2", er, { or_ with build := ended (.exited 2) or_.build }, some .mismatch),
    ("the refusal writes stdout", er, { or_ with build := { or_.build with stdout := x } }, some .mismatch),
    ("the refusal leaves an output directory", er, { or_ with outputExists := true }, some .mismatch),
    ("the refusal writes a second line", er,
      { or_ with build := { or_.build with stderr := "note\n".toUTF8 ++ or_.build.stderr } }, some .mismatch),
    ("the build of the accepted program refused", ea, { oa with build := or_.build, images := [] }, some .mismatch),
    ("the llvm image times out", ea, setImage oa "llvm" (ended .timedOut), some .timeout),
    ("the build times out", er, { or_ with build := ended .timedOut or_.build }, some .timeout),
    ("the lcb image exits 43 and the llvm image times out", ea,
      setImage (setImage oa "lcb" (ended (.exited 43))) "llvm" (ended .timedOut), some .mismatch)]
  for (label, e, o, v) in faults do
    check s!"planted observation: {label} is {shown v}" (judged e o == v)
  -- `childPid` reads the process id `Child.pid` returns (this one call to `Child.pid` leaks its
  -- child and two descriptors).
  let probe ← IO.Process.spawn { cmd := "true", stdin := .null, stdout := .piped, stderr := .piped }
  let viaLayout := childPid probe
  let viaLean := probe.pid
  discard probe.wait
  check s!"childPid reads the process id Child.pid returns: {viaLayout}" (viaLayout == viaLean && viaLayout != 0)
  -- Process endings.
  let began ← IO.monoMsNow
  let group ← runProcess cfg.spawner "find" #[".", "-maxdepth", "0", "-exec", "sleep", "60", ";"] work 300
  let took := (← IO.monoMsNow) - began
  check s!"a deadline kills the whole group (find and its sleep): {group.summary} after {took} ms"
    (group.ending == .timedOut && !group.heldOpen && took < 10000)
  -- A stand-in image (`imageSource`, run by this `lean`) through `runProcess` and `judge`, against
  -- the trapping program's answer. Lean's `Child.wait` reports 134 both for `exit 134` and for a
  -- death by SIGABRT.
  let leanPath ← IO.appPath
  unless leanPath.fileName == some "lean" do
    throw (IO.userError s!"selftest runs under lean --run (the stand-in image runs this lean), not {leanPath}")
  let imageScript := work / "image.lean"
  IO.FS.writeFile imageScript imageSource
  let trapFile := work / "trap-line"
  IO.FS.writeBinFile trapFile trapBytes
  let standIn (spawner : Spawner) (barrier : FilePath) (ending : String)
      (started : Binding → IO Unit := fun _ => pure ()) (watched : UInt32 → IO UInt32 := pure) : IO Run :=
    runProcess spawner leanPath.toString #["--run", imageScript.toString, trapFile.toString, barrier.toString, ending]
      work 60000 started watched
  let open_ := work / "open"
  IO.FS.writeFile open_ ""
  let withImages (r : Run) : Observation := { ot with images := ot.images.map fun (n, _) => (n, r) }
  let exited ← standIn cfg.spawner open_ "134"
  check s!"a stand-in image that writes the trap line and exits 134 passes as the trapping program: {exited.summary}"
    (exited.ending == .exited 134 && judged et (withImages exited) == some .pass)
  let aborted ← standIn cfg.spawner open_ "ABRT"
  check s!"a stand-in image that writes the trap line and dies by SIGABRT is a mismatch: {aborted.summary}"
    (aborted.ending == .signaled 6 && aborted.stderr.data == trapBytes.data &&
      judged et (withImages aborted) == some .mismatch)
  -- Wait (at most 60 s) until `ready`; whether it became ready.
  let await (ready : IO Bool) : IO Bool := do
    let limit := (← IO.monoMsNow) + 60000
    while !(← ready) && (← IO.monoMsNow) < limit do IO.sleep 1
    ready
  -- Two calls at once, ten times: one stand-in exits 134, the other dies by SIGABRT, both after
  -- writing the trap line and both released by one barrier file once `/proc` shows both running.
  -- A trial whose two children are not both seen running within 60 s fails (the barrier is still
  -- written, so its children end).
  let mut swaps : Array String := #[]
  for trial in [0:10] do
    let barrier := work / s!"barrier-{trial}"
    let running ← IO.mkRef 0
    let up := fun (_ : Binding) => running.modify (· + 1)
    let byExit ← IO.asTask (standIn cfg.spawner barrier "134" up) .dedicated
    let bySignal ← IO.asTask (standIn cfg.spawner barrier "ABRT" up) .dedicated
    let ready ← await (return (← running.get) == 2)
    IO.FS.writeFile barrier ""
    let byExit ← IO.ofExcept byExit.get
    let bySignal ← IO.ofExcept bySignal.get
    unless ready do swaps := swaps.push s!"trial {trial}: both children not running within 60 s"
    unless byExit.ending == .exited 134 && bySignal.ending == .signaled 6 do
      swaps := swaps.push s!"trial {trial}: {byExit.summary} and {bySignal.summary}"
  check s!"two calls whose stand-ins end at once, by exit 134 and by SIGABRT, each read their own ending (10 runs): {swaps}"
    swaps.isEmpty
  -- A misread process id: a call whose stand-in dies by SIGABRT (through `firstSpawner`) is given,
  -- as its child's id, the id of another call's child (through `otherSpawner`) that exits 134. The
  -- first call starts once the other child runs; the other child stays blocked on the barrier until
  -- the first call's lookup has finished (the first call returned, or `/proc` showed it the other
  -- child running under its own token). The first call must refuse that id rather than report the
  -- other's exit 134 as its own. Each spawner is new, so both calls are their spawner's first.
  let misreadControl (label : String) (firstSpawner otherSpawner : Spawner) : IO Unit := do
    let barrier := work / s!"barrier-misread-{label.replace " " "-"}"
    let otherPid ← IO.mkRef (none : Option UInt32)
    let looked ← IO.mkRef false
    let other ← IO.asTask (standIn otherSpawner barrier "134" (fun b => otherPid.set (some b.pid))) .dedicated
    let otherUp ← await (return (← otherPid.get).isSome)
    let first ← IO.asTask (do
        try
          let r ← standIn firstSpawner barrier "ABRT" (started := fun _ => looked.set true)
            (watched := fun _ => return (← otherPid.get).getD 0)
          pure s!"accepted {r.summary}"
        catch e => pure (toString e)) .dedicated
    let lookedUp ← await (return (← IO.hasFinished first) || (← looked.get))
    IO.FS.writeFile barrier ""
    let first ← IO.ofExcept first.get
    let other ← IO.ofExcept other.get
    check s!"{label}: a call given another call's child id refuses it, and that call reads its own ending \
      ({other.summary}; other child running in time {otherUp}, lookup finished in time {lookedUp}): {first}"
      (otherUp && lookedUp && (first.splitOn "it is not the child this runProcess call started").length == 2 &&
        other.ending == .exited 134)
  let newSpawner (name : String) : IO Spawner := do
    IO.FS.createDirAll (work / name)
    Spawner.new (work / name)
  misreadControl "one spawner" cfg.spawner cfg.spawner
  misreadControl "two spawners" (← newSpawner "spawn-a") (← newSpawner "spawn-b")
  -- The start time binds a call's reads to one process: while a stand-in runs, `watch` with its
  -- binding sees it running; and `awaitEnding` on it, whose `/proc` reads after the first show a
  -- later start time (the id taken by a process forked later), refuses it at its second read rather
  -- than watch the later process to its deadline (two seconds; at the deadline it would kill the
  -- stand-in's group, which the stand-in's ending would show).
  let barrier := work / "barrier-binding"
  let reads ← IO.mkRef (none : Option (String × String))
  let describe (r : Except IO.Error (String × Seen)) : String := match r with
    | .ok (s, .running) => s!"running since {s}"
    | .ok (s, .starting) => s!"starting since {s}"
    | .ok (s, .ended w) => s!"ended {w} since {s}"
    | .error e => toString e
  let bindingTask ← IO.asTask (standIn cfg.spawner barrier "0" (started := fun b => do
      let self ← IO.Process.getPID
      let same ← (watch self "" b.token b.pid (some b.start)).toBaseIO
      let statReads ← IO.mkRef 0
      let laterAfterFirst (pid : UInt32) : IO Stat := do
        let st ← readStat pid
        if (← statReads.modifyGet fun n => (n, n + 1)) == 0 then return st
        return { st with start := toString ((st.start.toNat?.getD 0) + 1) }
      let deadline := (← IO.monoMsNow) + 2000
      let later ← try
          let w ← awaitEnding self "" b.token b.pid deadline (fun _ => pure ()) laterAfterFirst
          pure s!"awaited {w} in {← statReads.get} reads"
        catch e => pure (toString e)
      reads.set (some (describe same, later)))) .dedicated
  let bindingUp ← await (return (← reads.get).isSome)
  IO.FS.writeFile barrier ""
  let bindingRun ← IO.ofExcept bindingTask.get
  let (same, later) := (← reads.get).getD ("not read", "not read")
  check s!"watch under a running child's binding sees it ({same}); awaitEnding whose later reads show a \
    later start time refuses it ({later}); the child {bindingRun.summary}"
    (bindingUp && same.startsWith "running" && (later.splitOn "another process has the id").length == 2 &&
      bindingRun.ending == .exited 0)
  -- A build that exits 0 and writes no images: the llvm image `concrete build` makes of `return 0`
  -- (built in its own directory), which exits 0 whatever its arguments, run in the loader's place.
  -- (Run by the loader it would be executed again: glibc's loader re-executes a static program.)
  let zeroDir := work / "zero"
  IO.FS.createDirAll zeroDir
  IO.FS.writeFile (zeroDir / "main.con") (program ["0"]).text
  let zeroBuild ← runProcess cfg.spawner cfg.loader.toString #["--library-path", cfg.libraryPath.toString,
    cfg.concrete.toString, "build", "main.con", "-o", "out"] zeroDir cfg.buildTimeoutMs
  let zero := zeroDir / "out" / "llvm.exe"
  let zeroRun ← runProcess cfg.spawner zero.toString #["build", "main.con", "-o", "out"] work cfg.imageTimeoutMs
  check s!"return 0 builds ({zeroBuild.summary}) to an image that exits 0 with no output: {zeroRun.summary}"
    (zeroBuild.ending == .exited 0 && zeroRun.ending == .exited 0 && zeroRun.stdout.isEmpty && zeroRun.stderr.isEmpty)
  let none_ ← observe { cfg with loader := zero } work ⟨.checked, accepted⟩
  check s!"a build that exits 0 without images is a mismatch: {none_.render}" (judged ea none_ == some .mismatch)
  -- A child that renames itself before `/proc` shows its token is refused, not judged: coreutils'
  -- multicall executable sets its name to its `argv[0]` (`prctl (PR_SET_NAME)`) as it starts.
  let truePath ← onPath "true"
  let renamed ← try pure s!"judged {(← observe { cfg with concrete := truePath } work ⟨.checked, accepted⟩).render}"
    catch e => pure (toString e)
  check s!"a builder that renames itself is refused: {renamed}" ((renamed.splitOn "it is not the child").length == 2)
  -- A refused child that ignores SIGTERM: coreutils' `env` (run under its token through the
  -- multicall executable's `--coreutils-prog`) sets SIGTERM to be ignored and executes `sleep`,
  -- whose name is not the token (the multicall executable names itself `env` as it starts), so the
  -- call refuses it. The lookup waits (at most 60 s) until `/proc/PID/status` shows SIGTERM ignored
  -- (bit 14 of the `SigIgn` mask), so the refusal comes after it is. With the grace period cut to 300 ms, the
  -- call sends SIGKILL and reaps the child rather than leave it running for the 30 s it sleeps.
  let ignoresTerm (pid : UInt32) : IO Bool := do
    let status ← try IO.FS.readFile s!"/proc/{pid}/status" catch _ => pure ""
    let some line := (status.splitOn "\n").find? (·.startsWith "SigIgn:") | return false
    -- Sixteen hexadecimal digits, most significant first: signal 15 is bit 6 of the seventh byte.
    let mask := bytesOfHex? ((line.drop "SigIgn:".length).toString.trimAscii).toString
    return mask.any fun m => m.size == 8 && (m.get! 6).toNat / 64 % 2 == 1
  let termIgnored ← IO.mkRef false
  let stubbornBegan ← IO.monoMsNow
  let stubborn ← try
      let r ← runProcess cfg.spawner "env" #["--coreutils-prog=env", "--ignore-signal=TERM", "sleep", "30"]
        work 60000 (watched := fun pid => do termIgnored.set (← await (ignoresTerm pid)); return pid)
        (graceMs := 300)
      pure s!"accepted {r.summary}"
    catch e => pure (toString e)
  let stubbornTook := (← IO.monoMsNow) - stubbornBegan
  check s!"a refused child that ignores SIGTERM is killed and reaped after the grace period \
    ({stubbornTook} ms, SIGTERM ignored in time {← termIgnored.get}): {stubborn}"
    ((← termIgnored.get) && (stubborn.splitOn "it is not the child").length == 2 &&
      (stubborn.splitOn "sent SIGKILL and reaped").length == 2 && stubbornTook < 10000)
  -- After the refused calls above (the two misread controls, the renamed builder and the child that
  -- ignores SIGTERM), no child process of this one remains, and so none is a zombie: a refused call
  -- reaps its own child.
  let self := toString (← IO.Process.getPID)
  let mut children : Array String := #[]
  for entry in ← FilePath.readDir "/proc" do
    let some pid := entry.fileName.toNat? | continue
    -- A process may end between the listing and the read.
    if let .ok s ← (readStat pid.toUInt32).toBaseIO then
      if s.parent == self then children := children.push s!"{pid} {s.name.quote} state {s.state}"
  let zombies := children.filter (·.endsWith "state Z")
  check s!"after the refused calls no child process remains: {zombies.size} zombies, {children.size} children {children}"
    (zombies.isEmpty && children.isEmpty)
  -- The toolchain digest: `sha256sum` agrees with the registered SHA-256 on the policy file.
  if let some policy ← IO.getEnv "CONCRETE_NATIVE_POLICY" then
    let viaTool ← fileDigest policy
    check s!"sha256sum and NativePolicy.hexDigest agree on the native tool policy ({viaTool})"
      (some viaTool == Concrete.NativePolicy.hexDigest (← IO.FS.readBinFile policy))
  else check "CONCRETE_NATIVE_POLICY is set" false
  -- The enumeration holds each source text once (`programs`), on each route.
  for (args, want) in ([(["--tokens", "14"], .ok (.grammar 14)), (["--atoms", "3"], .ok (.families 3)),
      ([], .ok (.families 4)), (["--tokens", "7"], .ok (.grammar 7)),
      (["--tokens", "7", "--tokens", "19"], .error "--tokens is given twice"),
      (["--tokens", "14", "--atoms", "3"], .error "--tokens excludes --atoms"),
      (["--tokens"], .error "--tokens has no value"), (["--atoms"], .error "--atoms has no value"),
      (["--tokens", "--atoms", "3"], .error "--tokens has no value before --atoms"),
      (["--token", "14"], .error "unexpected argument \"--token\""), (["14"], .error "unexpected argument \"14\""),
      (["--tokens", "014"], .error "--tokens expects a natural number")] : List (List String × Except String Space)) do
    let got := do spaceOf (← parseOptions spaceOptions args)
    let shown := match got with | .ok s => s.render | .error e => s!"refused: {e}"
    check s!"the arguments {args} name a space as stated: {shown}" (match got, want with
      | .ok s, .ok w => s == w
      | .error e, .error w => e.startsWith w
      | _, _ => false)
  -- A space with no case can be counted, and neither run nor merged.
  check "count answers for the grammar's 0 programs of at most 7 tokens"
    ((Space.grammar 7).cases.isEmpty && (← count ["--tokens", "7"]) == 0)
  let emptyLogs := work / "empty"
  for (label, args) in [("a space with no case", ["--tokens", "7", "--shard", "0/1"]),
      ("a shard with no case", ["--tokens", "14", "--shard", "724/725"])] do
    let ran ← try pure s!"exit {← run (args ++ ["--log", emptyLogs.toString, "--concrete", concrete.toString,
        "--unchecked", unchecked.toString])}"
      catch e => pure (toString e)
    check s!"run refuses {label} and writes no log: {ran}"
      ((ran.splitOn "a run of no case qualifies nothing").length == 2 && !(← emptyLogs.pathExists))
  let emptyHeader : Header := ⟨version, .grammar 7, 0, hex (spaceHash #[]), 0, 1⟩
  let emptySummary := summarize #[(emptyHeader.fileName, ⟨emptyHeader, #[staged.identity], {}⟩)] none
  check "summary refuses the log of a space with no case"
    (match emptySummary with | .error e => (e.splitOn "its logs qualify nothing").length == 2 | .ok _ => false)
  -- The unchecked builder's project, over the manifest of another checkout's copy.
  let project := work / "project"
  IO.FS.createDirAll project
  IO.FS.writeFile (project / "lake-manifest.json") "{}"
  writeProject (← IO.FS.realPath ".") project
  check "the unchecked builder's project keeps no Lake manifest of an earlier checkout"
    (!(← (project / "lake-manifest.json").pathExists) && (← (project / "lakefile.toml").pathExists))
  let space := (Space.families 3).cases
  let texts := space.foldl (fun (s : Std.HashSet (String × String)) c =>
    s.insert (c.route.render, c.program.text)) {}
  for s in [Space.families 3, .grammar 14] do
    check s!"the space {s.render} is read back from its header form" (Space.parse? s.render == some s)
  check s!"each source text is enumerated once per route at atoms 3: {texts.size} texts, {space.size} cases"
    (texts.size == space.size)
  -- Runs through `runShard` on shard 0 (and 1) of 3340 at atoms 0 (four cases a shard).
  let atoms := Space.families 0
  let shards := 3340
  let jobsDir := some (work / "jobs")
  -- An executable that is not a compiler: a copy of the coreutils executable `true` names, which
  -- refuses to run under any other name.
  let notCompiler ← IO.FS.readBinFile (← IO.FS.realPath truePath)
  let writeExecutable (path : FilePath) (bytes : ByteArray) : IO Unit := do
    IO.FS.writeBinFile path bytes
    IO.setAccessRights path { user := { read := true, write := true, execution := true } }
  -- Resume.
  let logs := work / "resume"
  let first ← runShard sources atoms 0 shards 1 0 logs jobsDir
  check s!"a first run runs every case of its shard: {first.ran} of {first.ids.size}"
    (first.ids.size > 0 && first.todo == first.ids.size && first.ran == first.ids.size && first.discarded == 0)
  check s!"a run's identity is its stage's: {first.identity.render}" (first.identity == staged.identity)
  let again ← runShard sources atoms 0 shards 1 0 logs jobsDir
  check s!"a resumed run with the same binaries runs nothing: {again.ran} of {again.todo}"
    (again.todo == 0 && again.discarded == 0)
  let changedPath := work / "concrete-changed"
  writeExecutable changedPath ((← IO.FS.readBinFile concrete).push 0)
  let changed ← runShard (.paths changedPath unchecked) atoms 0 shards 1 0 logs jobsDir
  check s!"a resumed run with a changed concrete binary runs every case again: {changed.ran} of \
    {changed.todo}, {changed.discarded} earlier lines discarded"
    (changed.identity.key != first.identity.key && changed.todo == first.ids.size &&
      changed.ran == first.ids.size && changed.discarded == first.ids.size)
  -- A builder replaced at its path during a run: after the first case's line, the path names
  -- another executable (written beside it and renamed over it, as an installer replaces a file).
  let swapPath := work / "concrete-swapped"
  writeExecutable swapPath (← IO.FS.readBinFile concrete)
  let swapped ← IO.mkRef false
  let swap ← runShard (.paths swapPath unchecked) atoms 0 shards 1 0 (work / "swap") jobsDir { recorded := fun _ _ => do
    unless ← swapped.get do
      writeExecutable (work / "concrete-swapped.new") notCompiler
      IO.FS.rename (work / "concrete-swapped.new") swapPath
      swapped.set true }
  check s!"a concrete binary replaced at its path after the first case changes nothing the run executes: \
    {swap.ran} of {swap.todo} under {swap.identity.key}, {swap.standing.failures.size} failing"
    ((← swapped.get) && swap.identity == first.identity && swap.ran == swap.ids.size &&
      swap.standing.failures.isEmpty && swap.standing.notRun == 0)
  -- Bundles: a bundle stages to the identity it was written from; one changed byte is refused.
  let bundled := work / "bundle"
  discard (bundle ["--out", bundled.toString, "--concrete", concrete.toString, "--unchecked", unchecked.toString])
  let fromBundle ← withStage (.bundle bundled) fun s => pure s.identity
  check s!"a bundle stages to the identity of the builders it was written from" (fromBundle == staged.identity)
  writeExecutable (bundled / "unchecked") ((← IO.FS.readBinFile (bundled / "unchecked")).push 0)
  let tampered ← try withStage (.bundle bundled) fun _ => pure "accepted" catch e => pure (toString e)
  check s!"a bundle whose unchecked builder has one byte appended is refused against its manifest"
    ((tampered.splitOn "differ from its manifest").length > 1)
  -- A bundle whose loader is not the policy's, with a manifest that names that loader.
  let forged := work / "forged"
  discard (bundle ["--out", forged.toString, "--concrete", concrete.toString, "--unchecked", unchecked.toString])
  let some loaderName := staged.config.loader.fileName | throw (IO.userError "no loader name")
  writeExecutable (forged / loaderName) ((← IO.FS.readBinFile (forged / loaderName)).push 0)
  let loaderDigest ← fileDigest (forged / loaderName)
  let files := staged.files.map fun (n, d) => (n, if n == loaderName then loaderDigest else d)
  let runtime := runtimeDigest (files.filter (!builderNames.contains ·.1))
  IO.FS.writeFile (forged / "manifest") ({ staged with identity := { staged.identity with runtime }, files }).manifest
  let forgedLoader ← try withStage (.bundle forged) fun _ => pure "accepted" catch e => pure (toString e)
  check s!"a bundle whose loader is not the policy's is refused even when its manifest names that loader"
    ((forgedLoader.splitOn "the native tool policy pins").length > 1)
  -- Summary, through `readLogs` and `summarize`, on its own logs: under identity A (the builders
  -- under test) shard 0's four cases pass; under identity B (`notCompiler` as both builders) shard
  -- 0's four cases (the same ids, a conflicting verdict) and shard 1's four (other coverage) are
  -- mismatches. Every other shard's log is opened by `openLog`, as `run` opens it.
  let fixture := work / "summary"
  let a ← runShard sources atoms 0 shards 1 0 fixture jobsDir
  let notCompilerPath := work / "not-a-compiler"
  writeExecutable notCompilerPath notCompiler
  let b0 ← runShard (.paths notCompilerPath notCompilerPath) atoms 0 shards 1 0 fixture jobsDir
  let b1 ← runShard (.paths notCompilerPath notCompilerPath) atoms 1 shards 1 0 fixture jobsDir
  check s!"the summary fixture: A passes {a.ids.size} cases, B fails {b0.standing.failures.size} + \
    {b1.standing.failures.size}"
    (a.identity == staged.identity && b0.identity == b1.identity && a.identity != b0.identity &&
      a.standing.failures.isEmpty && a.standing.notRun == 0 &&
      b0.standing.failures.size == b0.ids.size && b1.standing.failures.size == b1.ids.size)
  for index in [2:shards] do discard (openLog fixture { a.header with index } a.identity)
  let all ← readLogs fixture
  let refusedWith (r : Except String Report) (phrase : String) : Bool :=
    match r with | .error e => (e.splitOn phrase).length > 1 | .ok _ => false
  let errorOf (r : Except String Report) : String := match r with | .error e => e | .ok _ => "accepted"
  let mixed := summarize all none
  check s!"summary refuses to choose between two identities with lines: {errorOf mixed}"
    (refusedWith mixed "identities to choose from")
  let underA := summarize all (some a.identity.key)
  check s!"summary under A counts shard 0's {a.ids.size} passes, none of B's lines, the rest not run: {errorOf underA}"
    (match underA with
      | .ok r => r.identity == a.identity && r.standing.failures.isEmpty &&
        r.standing.counts.toList == [("pass", a.ids.size)] && r.standing.notRun + a.ids.size == a.header.cases &&
        r.discarded == b0.ids.size + b1.ids.size && r.standing.status == 3
      | .error _ => false)
  let underB := summarize all (some b0.identity.key)
  check s!"summary under B counts its {b0.ids.size + b1.ids.size} mismatches, none of A's passes: {errorOf underB}"
    (match underB with
      | .ok r => r.identity == b0.identity && r.standing.failures.size == b0.ids.size + b1.ids.size &&
        r.standing.counts.toList == [("MISMATCH", b0.ids.size + b1.ids.size)] &&
        r.standing.notRun + b0.ids.size + b1.ids.size == a.header.cases && r.discarded == a.ids.size &&
        r.standing.status == 1
      | .error _ => false)
  let key := some a.identity.key
  let text0 ← IO.FS.readFile (fixture / "shard-0-of-3340.tsv")
  -- One recorded expectation changed: A's line for id 0, verdict `pass` kept. The logs keep only
  -- A's lines, so this control does not depend on the identity filter.
  let isA0 (l : String) : Bool := l.startsWith "0\t" && (l.splitOn "\t")[4]? == some a.identity.key
  let stale ← match text0.splitOn "\n" |>.find? isA0 with
    | some line => match line.splitOn "\t" with
      | id :: fam :: route :: v :: k :: e :: rest =>
        let changedLine := "\t".intercalate (id :: fam :: route :: v :: k :: s!"{e} changed" :: rest)
        IO.ofExcept (parseLog "shard-0-of-3340.tsv" (text0.replace line changedLine))
      | _ => throw (IO.userError s!"malformed fixture line {line.quote}")
    | none => throw (IO.userError "no line for id 0 in the summary fixture")
  let onlyA (l : Log) : Log :=
    { l with identities := l.identities.filter (· == a.identity),
             rows := l.rows.filter fun k _ => k == a.identity.key }
  let staleSummary := summarize (all.map fun (n, l) => (n, onlyA (if n == "shard-0-of-3340.tsv" then stale else l))) none
  check s!"summary refuses a line recorded against another expectation: {errorOf staleSummary}"
    (refusedWith staleSummary "was recorded against")
  let missing := summarize (all.filter (·.1 != "shard-2-of-3340.tsv")) key
  check s!"summary refuses a missing shard: {errorOf missing}" (refusedWith missing "missing")
  let some shard0 := all.find? (·.1 == "shard-0-of-3340.tsv") | throw (IO.userError "no shard 0 log")
  let dup := summarize (all.push shard0) key
  check s!"summary refuses a duplicate shard: {errorOf dup}" (refusedWith dup "both hold")
  let count := summarize (all.map fun (n, l) => (n, { l with header := { l.header with cases := l.header.cases + 1 } })) key
  check s!"summary refuses a case count other than the enumeration's: {errorOf count}" (refusedWith count "the logs count")
  let zero := work / "zero"
  IO.FS.createDirAll zero
  let zh : Header := { a.header with index := 0, shards := 0 }
  IO.FS.writeFile (zero / zh.fileName) (zh.render ++ "\n" ++ a.identity.render ++ "\n")
  let zeroSummary ← try pure (summarize (← readLogs zero) none) catch e => pure (.error (toString e))
  check s!"summary refuses a 0/0 shard header: {errorOf zeroSummary}" (refusedWith zeroSummary "no header")
  let refusedLog (text phrase : String) : Bool :=
    match parseLog "log" text with | .error e => (e.splitOn phrase).length > 1 | .ok _ => false
  check "a log line under an undeclared identity is refused"
    (refusedLog (text0.replace (a.identity.render ++ "\n") "") "undeclared identity")
  check "a header with a leading zero in its shard index is refused"
    (refusedLog (text0.replace "shard=0/3340" "shard=00/3340") "no header")
  -- The observation every line records (`ObservationTrace`), on A's real pass line for id 0: each
  -- planted change of one field is refused, and so is the line without it.
  let some lineA0 := (text0.splitOn "\n").find? isA0 | throw (IO.userError "no line for id 0 in the summary fixture")
  let fieldsA0 := lineA0.splitOn "\t"
  let some traceA0 := fieldsA0[6]?.bind ObservationTrace.parse?
    | throw (IO.userError s!"A's line for id 0 records no observation: {lineA0.quote}")
  let withTrace (t : String) : String := text0.replace lineA0 ("\t".intercalate (fieldsA0.set 6 t))
  check s!"A's pass line for id 0 records its observation: {traceA0.render}"
    (traceA0.build.ending == .exited 0 && traceA0.images.map (·.1) == backends &&
      (parseLog "log" (withTrace traceA0.render)).isOk)
  let b := traceA0.build
  let mapImages (f : RunTrace → RunTrace) : ObservationTrace :=
    { traceA0 with images := traceA0.images.map fun (n, t) => (n, f t) }
  let plantedTraces : List (String × String) := [
    ("`-` alone, the form of a line with no observation", "-"),
    ("the build's exit 0 under the wait status 1 (signal 1)", { traceA0 with build := { b with wait := some 1 } }.render),
    ("the build's exit 0 under the wait status 65536 (17 bits)", { traceA0 with build := { b with wait := some 65536 } }.render),
    ("the build's exit 0 under the wait status 128 (a core-dump flag without a signal)",
      { traceA0 with build := { b with wait := some 128 } }.render),
    ("an image's SIGABRT under the wait status 262 (exit status 1 beside signal 6)",
      (mapImages fun t => { t with ending := .signaled 6, wait := some 262 }).render),
    ("an image's signal 65 under the wait status 65 (above SIGRTMAX)",
      (mapImages fun t => { t with ending := .signaled 65, wait := some 65 }).render),
    ("the build's stderr bytes changed (their digest is not the build trace's)",
      { traceA0 with buildStderr := "x".toUTF8 }.render),
    ("no build stderr field (round 8's form)",
      " ".intercalate ((traceA0.render.splitOn " ").filter (!·.startsWith "err="))),
    ("the build's exit 0 without a wait status", { traceA0 with build := { b with wait := none } }.render),
    ("the images' stdout digests in upper case", (mapImages fun t => { t with stdout := t.stdout.toUpper }).render),
    ("the images' stderr digests one digit short", (mapImages fun t => { t with stderr := t.stderr.drop 1 |>.toString }).render),
    ("no images after a build that exited 0", { traceA0 with images := [] }.render),
    ("the images in another order", { traceA0 with images := traceA0.images.reverse }.render),
    ("the build's exit status written 00", traceA0.render.replace "build=exited:0:" "build=exited:00:")]
  for (label, t) in plantedTraces do
    check s!"a pass line whose trace has {label} is refused" (refusedLog (withTrace t) "malformed observation")
  -- The wait statuses beside those: each is one a process ends with, and the trace reads.
  let possibleTraces : List (String × String) := [
    ("SIGABRT under the wait status 6", (mapImages fun t => { t with ending := .signaled 6, wait := some 6 }).render),
    ("SIGABRT with a core dump under the wait status 134",
      (mapImages fun t => { t with ending := .signaled 6, wait := some 134 }).render),
    ("signal 64 under the wait status 64", (mapImages fun t => { t with ending := .signaled 64, wait := some 64 }).render),
    ("exit 255 under the wait status 65280", (mapImages fun t => { t with ending := .exited 255, wait := some 65280 }).render)]
  for (label, t) in possibleTraces do
    check s!"a line whose trace has an image's {label} is read" (ObservationTrace.parse? t |>.isSome)
  check "a pass line without its observation field (v4's form) is refused"
    (refusedLog (text0.replace lineA0 ("\t".intercalate (fieldsA0.eraseIdx 6))) "malformed line")
  -- A v4 log, the form round 7 wrote: shard 0's log with the v4 header and each case line without
  -- its observation field. Resume (`runShard`, through `openLog`) and `summary` (through `readLogs`)
  -- both refuse it.
  let toV4 (text : String) : String := "\n".intercalate ((text.splitOn "\n").map fun l =>
    if l.startsWith s!"# {version} " then l.replace version "slice0-exhaustive v4"
    else if l.isEmpty || l.startsWith "#" then l
    else "\t".intercalate ((l.splitOn "\t").eraseIdx 6))
  let v4Logs := work / "v4"
  IO.FS.createDirAll v4Logs
  IO.FS.writeFile (v4Logs / "shard-0-of-3340.tsv") (toV4 text0)
  let v4Resume ← try
      let o ← runShard sources atoms 0 shards 1 0 v4Logs jobsDir
      pure s!"resumed: ran {o.ran} of {o.todo}"
    catch e => pure (toString e)
  check s!"a resumed run refuses a v4 log: {v4Resume}" ((v4Resume.splitOn "a slice0-exhaustive v4 log").length == 2)
  let v4Summary ← try pure s!"read {(← readLogs v4Logs).size} logs" catch e => pure (toString e)
  check s!"summary refuses a v4 log: {v4Summary}" ((v4Summary.splitOn "a slice0-exhaustive v4 log").length == 2)
  -- No recorded verdict is taken as it stands: a log whose real pass line of a trapping case
  -- has its llvm image's ending changed from `exited:134:34304` (exit 134) to `signaled:6:134`
  -- (death by SIGABRT with a core dump, a well-formed trace that `judge` finds a mismatch), and
  -- nothing else changed. The log still reads (`parseLog`). Unchanged, resume runs nothing and
  -- `summary` counts the case a pass; changed, both refuse the log, naming that line.
  let atomsSpace := atoms.cases
  let some trapId := (List.range atomsSpace.size).find? fun id => match atomsSpace[id]?.map expect with
      | some (.ok (.trap ..)) => true
      | _ => false
    | throw (IO.userError s!"no trapping case at {atoms.render}")
  let trapShard := trapId % shards
  let trapLogs := work / "trap"
  discard (runShard sources atoms trapShard shards 1 0 trapLogs jobsDir)
  let trapName := s!"shard-{trapShard}-of-{shards}.tsv"
  let trapText ← IO.FS.readFile (trapLogs / trapName)
  let some trapLine := (trapText.splitOn "\n").find? (·.startsWith s!"{trapId}\t")
    | throw (IO.userError s!"no line for the trapping case {trapId} in {trapName}")
  let editedLine := trapLine.replace " llvm=exited:134:34304:" " llvm=signaled:6:134:"
  let editedText := trapText.replace trapLine editedLine
  let trapAgain ← runShard sources atoms trapShard shards 1 0 trapLogs jobsDir
  let withTrapLog (text : String) : Except String Report := do
    let log ← parseLog trapName text
    summarize (all.map fun (n, l) => if n == trapName then (n, log) else (n, l)) key
  let trapCounted := match withTrapLog trapText with
    | .ok r => r.standing.failures.isEmpty && (r.standing.counts.toList.lookup "pass").getD 0 ≥ trapAgain.ids.size
    | .error _ => false
  check s!"the trapping case {trapId}'s real pass line {trapLine.quote} is resumed and counted as it stands: \
    resume ran {trapAgain.ran} of {trapAgain.todo}, {errorOf (withTrapLog trapText)}"
    (trapAgain.todo == 0 && trapAgain.standing.failures.isEmpty && trapCounted)
  let named := s!"(id {trapId}) records pass, but the observation it records is judged MISMATCH"
  let editedSummary := withTrapLog editedText
  IO.FS.writeFile (trapLogs / trapName) editedText
  let editedResume ← try
      let o ← runShard sources atoms trapShard shards 1 0 trapLogs jobsDir
      pure s!"resumed: ran {o.ran} of {o.todo}, status {o.standing.status}"
    catch e => pure (toString e)
  check s!"with that line's llvm ending changed to signaled:6:134 the log still reads, and resume refuses it \
    ({editedResume}) and so does summary ({errorOf editedSummary})"
    (editedLine != trapLine && (parseLog trapName editedText).isOk &&
      (editedResume.splitOn named).length == 2 && refusedWith editedSummary named)
  -- The first INFRA line stops the run: worker 0's `main.con` is a directory, so `observe` fails
  -- on the first case it takes, and that worker is the only one.
  let infraJobs := work / "infra-jobs"
  IO.FS.createDirAll (infraJobs / "job0" / "main.con")
  let infra ← runShard sources atoms 0 shards 1 0 (work / "infra") (some infraJobs)
  check s!"a run stops at its first INFRA line and does not qualify: {infra.ran} of {infra.todo} run, \
    exit {infra.standing.status}, {infra.infra}"
    (infra.ids.size > 1 && infra.ran == 1 && infra.standing.notRun + 1 == infra.ids.size &&
      infra.standing.status == 1 && (infra.infra.any fun l => (l.splitOn "\tINFRA\t").length == 2))
  -- Two workers whose `main.con` are both directories, on shard 0's four cases, five times, with
  -- the interleaving forced by `Hooks`: each worker's first claim waits until both have claimed,
  -- so both run a case; the first worker to reach `Hooks.recorded` after writing its INFRA line
  -- (it has done nothing since that critical section) is held there until the other has written its own line and tried another claim. That
  -- claim comes after the first INFRA line was written and must be refused. Each run must write
  -- two lines, the first INFRA line first, and name it.
  let pairJobs := work / "pair-jobs"
  for k in [0, 1] do IO.FS.createDirAll (pairJobs / s!"job{k}" / "main.con")
  let mut pairFailures : Array String := #[]
  for trial in [0:5] do
    let pairLogs := work / s!"pair-{trial}"
    let claims ← IO.mkRef 0
    let first ← IO.mkRef (none : Option Nat)
    let afterFirst ← IO.mkRef (#[] : Array (Nat × Option Nat))
    -- A hook whose wait expired (the interleaving was not forced), which fails the trial.
    let expired ← IO.mkRef (#[] : Array String)
    let hooks : Hooks := {
      claimed := fun k slot => do
        if (← first.get).isSome then afterFirst.modify (·.push (k, slot))
        if slot.isSome then
          if (← claims.modifyGet fun n => (n, n + 1)) < 2 then
            unless ← await (return (← claims.get) ≥ 2) do
              expired.modify (·.push s!"worker {k}: the other claim not made within 60 s")
      recorded := fun k _ => do
        let isFirst ← first.modifyGet fun f => if f.isNone then (true, some k) else (false, f)
        if isFirst then
          unless ← await (return (← afterFirst.get).any (·.1 != k)) do
            expired.modify (·.push s!"worker {k}: the other worker's later claim not made within 60 s") }
    let pair ← runShard sources atoms 0 shards 2 0 pairLogs (some pairJobs) hooks
    let rows := ((← IO.FS.readFile (pairLogs / pair.header.fileName)).splitOn "\n").filter
      fun l => !l.isEmpty && !l.startsWith "#"
    let afterFirst ← afterFirst.get
    let expired ← expired.get
    unless expired.isEmpty && pair.ids.size > 2 && pair.ran == 2 && (← claims.get) == 2 && rows.length == 2 &&
        afterFirst.all (·.2.isNone) && afterFirst.size == 2 && pair.infra == rows.head? &&
        rows.all (fun l => (l.splitOn "\tINFRA\t").length == 2) && pair.standing.status == 1 do
      pairFailures := pairFailures.push s!"trial {trial}: ran {pair.ran}, {rows.length} lines, claims after the \
        first INFRA line {afterFirst}, named {pair.infra}, expired waits {expired}"
  check s!"two workers that both claimed a case, then failed, take no case after the first INFRA line is \
    written and name that line (5 runs, interleaving forced): {pairFailures}" pairFailures.isEmpty
  -- Descriptors: every case of atoms 3 (one shard) through `runShard` with four jobs, under a soft
  -- limit of 256 open descriptors (`prlimit`, util-linux like `setsid` below). The builders are
  -- `notCompiler`, so each case runs one process through `runProcess`. The open descriptors
  -- (`/proc/self/fd`) are counted before the run, after every case's line, and after the run.
  -- Every earlier fixture has ended with its pipes closed, so the count before is a settled one;
  -- the one fixture that leaves a process holding pipes open runs after this control.
  let openFds : IO Nat := return (← FilePath.readDir "/proc/self/fd").size
  let softLimit : IO String := do
    let limits ← IO.FS.readFile "/proc/self/limits"
    let some line := (limits.splitOn "\n").find? (·.startsWith "Max open files")
      | throw (IO.userError "/proc/self/limits has no Max open files line")
    match ((line.drop "Max open files".length).toString.splitOn " ").filter (!·.isEmpty) with
    | soft :: _ => pure soft
    | [] => throw (IO.userError s!"/proc/self/limits: {line.quote}")
  let setSoftLimit (n : String) : IO Unit := do
    let out ← IO.Process.output
      { cmd := "prlimit", args := #["--pid", toString (← IO.Process.getPID), s!"--nofile={n}:"] }
    unless out.exitCode == 0 && (← softLimit) == n do
      throw (IO.userError s!"prlimit --nofile={n}: exit {out.exitCode}, {out.stderr.quote}")
  let fdAtoms := Space.families 3
  let fdJobs := 4
  let previousLimit ← softLimit
  setSoftLimit "256"
  let before ← openFds
  let peak ← IO.mkRef before
  let fdRun ← tryFinally
    (runShard (.paths notCompilerPath notCompilerPath) fdAtoms 0 1 fdJobs 0 (work / "fds")
      (some (work / "fd-jobs")) { recorded := fun _ _ => do let n ← openFds; peak.modify (max n) })
    (setSoftLimit previousLimit)
  let after ← openFds
  let peak ← peak.get
  -- Per job at most: its two output pipes, a `/proc` file and a file it writes; and the log.
  let bound := before + 4 * fdJobs + 1
  check s!"{fdRun.ran} cases ({fdAtoms.render}) under a limit of 256 descriptors keep the count: \
    {before} before, at most {peak} during (bound {bound}), {after} after; {fdRun.infra}"
    (fdRun.ran ≥ 20000 && fdRun.ran == fdRun.ids.size && fdRun.infra.isNone && after == before &&
      peak ≤ bound)
  -- A process that leaves the session and holds the pipes: its pipes, and the threads reading
  -- them, stay open until its `sleep` ends, 20 s later.
  let began ← IO.monoMsNow
  let escaped ← runProcess cfg.spawner "setsid" #["-f", "sleep", "20"] work 300
  let took := (← IO.monoMsNow) - began
  check s!"a process that leaves the session holding the pipes does not hang the harness: {escaped.summary} after {took} ms"
    (escaped.ending == .timedOut && escaped.heldOpen && took < 10000)
  IO.FS.removeDirAll work
  return if (← failures.get) == 0 then 0 else 1

/-! ## The fixture inventory -/

/-- What both builders must do with a program of the inventory on one route. -/
inductive Demand where
  /-- The specification's answer. -/
  | answer (expected : Expected)
  /-- A resource limit of the compiler stops the build before it has an answer: exit 2 and this line. -/
  | cutoff (line : String)

def Demand.render : Demand → String
  | .answer expected => expected.render
  | .cutoff line => s!"exit 2, {line.quote}"

/-- The scanner stops first; the backend's limit applies to a program the front end accepts. The
builders do not print a refusal's required slice, so only the specification is held to it; a refusal's
stage is held to the opening of the printed line (`opensAs`). -/
def demandOf (f : Inventory.Fixture) (route : Route) : Demand :=
  let backend := f.lcb.map fun c => match route with
    | .checked => c.checked
    | .unchecked => c.unchecked
  match f.scanner, backend with
  | some c, _ => .cutoff s!"RESOURCE: integer digit at byte {c.place.start} exceeds limit {c.limit} \
      [rule {ruleText c.rule}, {f.path}:{c.place.line}:{c.place.column}, bytes {c.place.start}..{c.place.stop}]\n"
  | none, some c =>
    let what := if c.resource == "ssa-work-ticks" then
        s!"SSA checking: attempted tick {Concrete.groupedDigits c.measured} exceeds \
          `budgets.ssa-work-ticks` = {Concrete.groupedDigits c.limit} in `Concrete.toml`"
      else s!"{c.resource}: {c.measured} exceeds limit {c.limit}"
    .cutoff s!"BACKEND-LIMIT: incomplete (LCB backend: {what})\n"
  | none, none => .answer <| (f.outcome route).expected <| match f.outcome route with
    | .traps _ trap => (trap.line f.path).toUTF8
    | _ => .empty

def Demand.judge (path : String) (o : ObservationTrace) : Demand → Verdict
  | .answer expected => Harness.judge expected o path
  | .cutoff line => judgeStop o 2 (· == line)

/-- `inventory`: the fixture inventory against its files, the specification and both builders. The
builders run only if the specification agrees. Every plant is judged on the same data or the same real
observation as the row it changes. -/
def inventory (args : List String) : IO UInt32 := do
  let opts ← IO.ofExcept (parseOptions ("--jobs" :: "--builders" :: builderOptions) args)
  let jobs ← IO.ofExcept (natOption opts "--jobs" 1)
  let builders ← buildersOf opts
  let failures ← IO.mkRef 0
  let fail (line : String) : IO Unit := do
    IO.println s!"  FAIL {line}"
    failures.modify (· + 1)
  let check (label : String) (result : Except String Unit) : IO Unit :=
    match result with
    | .ok () => IO.println s!"  ok   {label}"
    | .error why => fail s!"{label}: {why}"
  let text ← IO.FS.readFile "docs/grammar/slice0-fixtures.json"
  let recorded ← IO.ofExcept (Inventory.parse text)
  let rows ← IO.ofExcept (← (recorded.check fixtureRoot).run)
  -- The specification.
  for d in ← IO.ofExcept (compare rows) do fail s!"specification: {d.render}"
  let json ← IO.ofExcept (Lean.Json.parse text)
  for p in plants do
    check s!"planted expectation: {p.fixture}: {p.subject} {p.field}" (p.caught json rows)
  for p in stderrPlants do
    check s!"planted stderr: {p.fixture}: {p.route.render}: {p.stderr.quote}" (p.caught rows)
  let absent := (Inventory.edit ["fixtures", "answer.con"] (fun _ => none) json).compress
  check "planted expectation: answer.con has no row" <|
    match ← ((← IO.ofExcept (Inventory.parse absent)).check fixtureRoot).run with
    | .error why => if why.startsWith "programs without an expectation: [answer.con];" then .ok () else .error why
    | .ok _ => .error "not reported"
  IO.println s!"specification: {rows.length} programs on both routes, {← failures.get} failures"
  unless (← failures.get) == 0 do return 1
  -- The builders.
  withStage builders fun staged => do
  let work ← IO.FS.createTempDir
  let start ← IO.monoMsNow
  -- A build that meets a backend limit is by far the longest (minutes on the unchecked route,
  -- ISS-0196), so it starts first and has a longer deadline than a case of the enumeration.
  let (long, short) := rows.partition (·.1.lcb.isSome)
  let todo := ((long ++ short).flatMap fun (f, source) => [Route.checked, .unchecked].map (f, source, ·)).toArray
  let cfg := { staged.config with buildTimeoutMs := 1200000 }
  let next ← IO.mkRef 0
  let observed ← IO.mkRef (∅ : Std.HashMap (String × String) ObservationTrace)
  let worker (k : Nat) : IO Unit := do
    let dir := work / s!"job{k}"
    IO.FS.createDirAll dir
    repeat
      let some (f, source, route) := todo[← next.modifyGet fun n => (n, n + 1)]? | break
      let label := s!"{f.name}: {route.render}"
      try
        let o ← observeFile cfg dir route f.path source
        let trace ← IO.ofExcept o.trace
        observed.modify (·.insert (f.name, route.render) trace)
        let demand := demandOf f route
        let verdict := demand.judge f.path trace
        unless verdict == .pass do
          fail s!"{label}: {verdict.render}: expected {demand.render}, observed {o.render}"
      catch e => fail s!"{label}: {e}"
  let tasks ← (List.range (max jobs 1)).mapM fun k => IO.asTask (worker k) .dedicated
  for t in tasks do IO.ofExcept t.get
  IO.FS.removeDirAll work
  IO.println s!"builders: {todo.size} builds in {((← IO.monoMsNow) - start) / 1000} s, {← failures.get} failures"
  -- Wrong demands against the observations just judged. The plants above changed the inventory; these
  -- show that a builder's line is compared in full, the resource limits' included.
  let observed ← observed.get
  let wrong (label name : String) (route : Route) (change : Inventory.Fixture → Inventory.Fixture) : IO Unit :=
    check s!"planted demand: {name}: {route.render}: {label}" do
      let some (f, _) := rows.find? (·.1.name == name) | throw "no row"
      let some trace := observed[(name, route.render)]? | throw "no observation"
      let verdict := (demandOf (change f) route).judge f.path trace
      unless verdict == .mismatch do throw s!"judged {verdict.render}"
  let limit := Inventory.overLimit
  -- The stage alone: both cite `Lexed@2`, and the rest of the row stays right.
  let restage (stage : Stage) : Exhaustive.Outcome → Exhaustive.Outcome
    | .refuses r => .refuses { r with stage }
    | other => other
  for route in [Route.checked, .unchecked] do
    for (name, stage) in [("review/bad_utf8.con", Stage.lex), ("review/lex_before_parse.con", .encoding)] do
      wrong s!"the stage {stage.render} alone" name route fun f =>
        { f with checked := restage stage f.checked, unchecked := restage stage f.unchecked }
    wrong "the source refusal in place of the scanner's limit" limit route ({ · with scanner := none })
    wrong "another digit at the scanner's limit" limit route fun f =>
      { f with scanner := f.scanner.map fun c => { c with place := { c.place with start := c.place.start - 1 } } }
    wrong "another measurement at the backend's limit" "lcb_value_limit.con" route fun f =>
      let more (c : Inventory.BackendCutoff) := { c with measured := c.measured + 1 }
      { f with lcb := f.lcb.map fun c => ⟨more c.checked, more c.unchecked⟩ }
    wrong "an image in place of the backend's limit" "lcb_value_limit.con" route ({ · with lcb := none })
  wrong "the scanner's limit one digit early" Inventory.atLimit .checked fun f =>
    { f with scanner := (rows.find? (·.1.name == limit)).bind (·.1.scanner) }
  wrong "another site number alone" "two_site_second_trap.con" .unchecked fun f =>
    { f with unchecked := match f.unchecked with
      | .traps exit trap => .traps exit { trap with site := trap.site + 1 }
      | other => other }
  return if (← failures.get) == 0 then 0 else 1

/-- `trace FILE`: the check, answered through `Concrete.CheckAnswer`, that FILE has at least one line,
ends with a newline, and that `ObservationTrace.parse?` reads every line. -/
def trace (args : List String) : IO UInt32 := do
  let [file] := args | throw (IO.userError "trace expects one file of observation traces")
  let text ← IO.FS.readFile file
  Concrete.CheckAnswer.check do
    let (last, observations) := match (text.splitOn "\n").reverse with
      | last :: rest => (last, rest.reverse)
      | [] => ("", [])
    Concrete.CheckAnswer.require (last.isEmpty && !observations.isEmpty) s!"{file}: no line, or no final newline"
    for o in observations do
      Concrete.CheckAnswer.require (ObservationTrace.parse? o).isSome s!"malformed observation {o.quote}"

/-- The entry point of `scripts/checks/compiler/slice0_exhaustive.lean`. -/
def main (args : List String) : IO UInt32 := do
  match args with
  | "count" :: rest => count rest
  | "show" :: rest => showCase rest
  | "prepare" :: rest => prepare rest
  | "bundle" :: rest => bundle rest
  | "run" :: rest => run rest
  | "summary" :: rest => summary rest
  | "trace" :: rest => trace rest
  | "selftest" :: rest => selftest rest
  | "inventory" :: rest => inventory rest
  | _ =>
    IO.eprintln "usage: slice0_exhaustive.lean count|show ID|prepare|bundle|run|summary DIR|trace FILE|selftest|inventory \
      (see ConcreteChecks/Exhaustive/Harness.lean)"
    return 2

/-! The nightly `planted` job patches the source evaluator so that `Concrete.SourcePreparationProof` no
longer builds, and then builds this module and runs it (`scripts/checks/compiler/wrong_compiler.lean`,
`evaluatorBug`). Importing that proof, directly or not, would stop the job before its comparison. -/
run_cmd
  if (← Lean.getEnv).header.moduleNames.contains `Concrete.SourcePreparationProof then
    throwError "the exhaustive harness imports Concrete.SourcePreparationProof"

end Exhaustive.Harness
