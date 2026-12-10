import ConcreteChecks.Exhaustive.Expect
import Std.Sync.Mutex
import Concrete.Native.Policy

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
bundle --out DIR [--concrete PATH] [--unchecked PATH]
run --shard I/N --log DIR [--atoms N] [--jobs J] [--seconds S]
    [--concrete PATH] [--unchecked PATH] [--builders DIR] [--work DIR]
summary DIR [--identity KEY]
```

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
`--builders DIR` takes the builders and their runtime closure from a directory `bundle` wrote
(`concrete`, `unchecked`, the loader, the libraries and `manifest`: the identity declaration and
one `DIGEST  NAME` line for each file, sorted by name). The run stages that directory as above and
refuses it unless the staged manifest is exactly the bundle's. This also refuses a bundle built for
another native tool policy or target.

`run` handles the ids `≡ I (mod N)` and appends one line per case to `DIR/shard-I-of-N.tsv`
(`id, family, route, verdict, identity, expected, trace`, followed by the rendered observation and
the source when the verdict is not `pass`). The trace (`ObservationTrace`) records the observation
the verdict was judged on, on every line, `pass` lines included: for the build and each image, how
it ended, the raw wait status `/proc` showed, and the SHA-256 of its stdout and of its stderr; an
`INFRA` line, which has no observation, records `-`. The log's header names the harness version
(`slice0-exhaustive v5`), the bound, the number of
cases and a hash of every case (route and bytes), so a log written by another enumeration is
refused. Every line is bound to the identity of what produced it (`Identity`): the SHA-256 of the
staged `concrete` executable, of the staged unchecked builder, of the staged runtime closure (the
loader and its libraries, as the manifest lists them) and of the native tool policy file, and the
native target. Each run declares its identity in the log (`# identity KEY components`, KEY the SHA-256
of the components) unless the log already does, and every line carries KEY. A rerun with the same
arguments counts only the lines of its own identity: it discards the others, says how many, and
runs their cases again. Among its own lines it skips every id whose last line has a final verdict
(`pass`, `MISMATCH`, `GAP`) and retries `TIMEOUT` and `INFRA`; a final line whose recorded
expectation is not the current specification's answer is refused (use a fresh directory). A log
without a final newline, a noncanonical header or declaration (so also a header of `0` shards), a
log of another harness version (every log before `v5`, whose `pass` lines record no observation and
were judged by an observer that could take another child's ending), an identity declared twice, a
malformed line or trace (`parseLog`), an id outside the shard, a line under an undeclared
identity, or a duplicate final verdict under one identity is refused. `--seconds` stops taking new
cases after that many seconds, so a slice can be resumed later.

`summary` merges the logs of one directory. It reads each as `run` does (`parseLog`, which refuses
another harness version) and refuses logs of different shard counts, bounds or enumerations, a case
count other than the enumeration's own, two logs of one
shard, and a missing shard. It counts the lines of one identity: `--identity KEY`, or else the only
identity with lines (with no line anywhere, the only declared identity); with several, it lists
them and refuses. Lines of other identities are not counted, and their number is reported. Every
counted line's recorded expectation must be the current specification's answer for its case
(`expect`, the same oracle `run` uses); a line recorded against another answer is refused. Shards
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
builders and images do neither. A refused call stops its own child (`SIGTERM`) and reaps it. The
process id is read through
`childPid`, not Lean's `Child.pid`, which leaks the child and its two pipe descriptors on every
call (Lean 4.35). In CI run 48467509245
(aarch64, bound 4) that exhausted the descriptor limit: shard 6 of 8 recorded 31,273 passes, then
every later case was `INFRA` (`too many open files`). One leak remains by design: a process that
leaves its session and holds the pipes past the grace period keeps them, and the thread reading
each one, for the rest of the run (`runProcess`; that case is `TIMEOUT`).
-/

open System Exhaustive

namespace Exhaustive.Harness

def version : String := "slice0-exhaustive v5"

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

/-- The ending a wait status gives: the terminating signal in its low seven bits, or zero there and
the exit status in bits 8 to 15 (bit 7 is the core-dump flag). -/
def decodeWait (status : Nat) : Ending :=
  if status % 128 == 0 then .exited (status / 256 % 256) else .signaled (status % 128)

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
and token. -/
def watch (parent : UInt32) (forker token : String) (pid : UInt32) (start? : Option String) :
    IO (String × Seen) := do
  let s ← readStat pid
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

/-- Kill every process of the group `pgid`. -/
def killGroup (pgid : UInt32) (signal : String := "KILL") : IO Unit := do
  let kill ← IO.Process.spawn
    { cmd := "kill", args := #[s!"-{signal}", "--", s!"-{pgid}"], stdin := .null, stdout := .null, stderr := .null }
  discard kill.wait

/-- Watch `pid` (`watch`) until it ends under `token` or `deadline` passes, every read after the
first bound to the start time of the first; at the deadline, kill its group, but only if `/proc`
has shown it running under `token`, else refuse it. `started` receives the binding once the process
is seen running. Returns the zombie's raw wait status, or `none` at the deadline. -/
def awaitEnding (self : UInt32) (forker token : String) (pid : UInt32) (deadline : Nat)
    (started : Binding → IO Unit) : IO (Option Nat) := do
  let mut delay := 1
  let mut running := false
  let mut start := none
  repeat
    let (s, seen) ← watch self forker token pid start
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

/-- How long a refused call waits for its own child to end after `SIGTERM`. -/
def refusalGraceMs : Nat := 10000

/-- `runProcess` once its link is named `token`: start `named` and read how it ended. -/
def runChild (cmd : String) (named : FilePath) (token : String) (args : Array String) (cwd : FilePath)
    (timeoutMs : Nat) (started : Binding → IO Unit) (watched : UInt32 → IO UInt32) : IO Run := do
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
      -- A refused id: stop this call's own child through the runtime, which knows its id, and reap
      -- it, so it does not stay a zombie.
      child.kill
      let limit := (← IO.monoMsNow) + refusalGraceMs
      let mut reaped := false
      repeat
        if (← child.tryWait).isSome then
          reaped := true
          break
        if (← IO.monoMsNow) > limit then break
        IO.sleep 5
      if reaped then throw e
      throw (IO.userError s!"{e}; its own child did not end within {refusalGraceMs} ms of SIGTERM and is left running")
  let mut ending := match wait with
    | some status => decodeWait status
    | none => .timedOut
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
own child is then sent `SIGTERM` by the runtime (`Child.kill`, which uses the runtime's id) and
reaped, or, if it has not ended `refusalGraceMs` later, reported as left running. -/
def runProcess (spawner : Spawner) (cmd : String) (args : Array String) (cwd : FilePath)
    (timeoutMs : Nat) (started : Binding → IO Unit := fun _ => pure ())
    (watched : UInt32 → IO UInt32 := pure) : IO Run := do
  let target ← if !cmd.contains '/' then onPath cmd
    else if (FilePath.mk cmd).isAbsolute then pure (FilePath.mk cmd)
    else throw (IO.userError s!"runProcess {cmd}: a relative path")
  let token := s!"child-{← freshToken}"
  -- The kernel keeps 15 bytes of a name (`TASK_COMM_LEN`).
  unless token.utf8ByteSize ≤ 15 do throw (IO.userError s!"token {token} is longer than 15 bytes")
  let link ← spawner.take target
  let named := spawner.dir / token
  IO.FS.rename link named
  tryFinally (runChild cmd named token args cwd timeoutMs started watched)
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
64 lowercase hexadecimal digits; a wait status of 65536 or more; an exit or signal without a wait
status, or with one that does not decode to it (`decodeWait`); a `timeout` (the deadline passed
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
  unless wait.all (· < 65536) do none
  let consistent := match ending, heldOpen with
    | .exited _, _ | .signaled _, _ => wait.map decodeWait == some ending
    | .timedOut, false => wait.isNone
    | .timedOut, true => true
    | .missing, _ => wait.isNone && out == empty && err == empty
  unless consistent do none
  let t : RunTrace := ⟨ending, heldOpen, wait, out, err⟩
  unless t.render == s do none
  return t

/-- What a log row records of an observation: the build's trace, whether it left an output
directory, and each image's trace. -/
structure ObservationTrace where
  build : RunTrace
  outputExists : Bool
  images : List (String × RunTrace)

/-- `build=TRACE`, then `out` if the build left an output directory, then `NAME=TRACE` for each
image, separated by single spaces. -/
def ObservationTrace.render (o : ObservationTrace) : String :=
  " ".intercalate (s!"build={o.build.render}" :: (if o.outputExists then ["out"] else []) ++
    o.images.map fun (name, t) => s!"{name}={t.render}")

/-- Parse an observation trace in exactly its rendered form. Refused, besides another form or a
refused `RunTrace`: image names other than none or exactly `backends` in order, images after a
build that did not exit 0, and none after one that did (`observe` runs both images exactly when the
build exits 0). -/
def ObservationTrace.parse? (s : String) : Option ObservationTrace := do
  let first :: rest := s.splitOn " " | none
  let build ← (first.dropPrefix? "build=").bind (RunTrace.parse? ·.toString)
  let (outputExists, rest) := match rest with
    | "out" :: rest => (true, rest)
    | rest => (false, rest)
  let images ← rest.mapM fun w => match w.splitOn "=" with
    | [name, t] => (RunTrace.parse? t).map (name, ·)
    | _ => none
  unless images.map (·.1) == (if build.ending == .exited 0 then backends else []) do none
  let o : ObservationTrace := ⟨build, outputExists, images⟩
  unless o.render == s do none
  return o

/-- The SHA-256 of `bytes`, in lowercase hexadecimal. -/
def digestOf (bytes : ByteArray) : Except String String :=
  match Concrete.NativePolicy.hexDigest bytes with
  | some d => .ok d
  | none => .error s!"{bytes.size} bytes exceed SHA-256's length bound"

def Run.trace (r : Run) : Except String RunTrace :=
  return ⟨r.ending, r.heldOpen, r.wait, ← digestOf r.stdout, ← digestOf r.stderr⟩

def Observation.trace (o : Observation) : Except String ObservationTrace :=
  return ⟨← o.build.trace, o.outputExists, ← o.images.mapM fun (name, r) => return (name, ← r.trace)⟩

/-- Build `c` in `dir` with its route's builder and run both images. An image the build did not
write is `missing`, a finding rather than a harness failure. -/
def observe (cfg : Config) (dir : FilePath) (c : Case) : IO Observation := do
  IO.FS.writeFile (dir / "main.con") c.program.text
  if ← (dir / "out").pathExists then IO.FS.removeDirAll (dir / "out")
  let build ← runProcess cfg.spawner cfg.loader.toString #["--library-path", cfg.libraryPath.toString,
    (cfg.builder c.route).toString, "build", "main.con", "-o", "out"] dir cfg.buildTimeoutMs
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
  dir : FilePath
  config : Config
  identity : Identity
  /-- Every staged file by name with its digest: both builders, the loader and its libraries. -/
  files : Array (String × String)

/-- The manifest of a stage: its identity declaration, then one `DIGEST  NAME` line per file. -/
def Staged.manifest (s : Staged) : String := s!"{s.identity.render}\n{manifestLines s.files}"

/-- Remove a stage (its directory is read-only). -/
def unstage (dir : FilePath) : IO Unit := do
  IO.setAccessRights dir { user := { read := true, write := true, execution := true } }
  IO.FS.removeDirAll dir

/-- Copy `b`'s builders, the policy's dynamic loader and every library it maps for them into a
fresh private directory; make the copies and the directory read-only, except an empty writable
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
  let dir ← IO.FS.createTempDir
  try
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
    let staged : Staged := ⟨dir, config, identity, files⟩
    if let .bundle d := b then
      let recorded ← IO.FS.readFile (d / "manifest")
      unless recorded == staged.manifest do
        throw (IO.userError s!"{d}: the staged builders differ from its manifest:\n{recorded}staged:\n{staged.manifest}")
    return staged
  catch e =>
    unstage dir
    throw e

/-- Stage `b`, run `act` on the stage, and remove it. -/
def withStage {α : Type} (b : Builders) (act : Staged → IO α) : IO α := do
  let s ← stage b
  try act s finally unstage s.dir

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

/-- Parse a header in exactly its rendered form (no leading zeros), of a shard `I/N` with
`I < N`; so a header with no shards is refused. -/
def Header.parse? (line : String) : Option Header := do
  let ["#", name, v, atoms, cases, space, shard] := line.splitOn " " | none
  let some atoms := (atoms.dropPrefix? "atoms=").bind (·.toString.toNat?) | none
  let some cases := (cases.dropPrefix? "cases=").bind (·.toString.toNat?) | none
  let some space := (space.dropPrefix? "space=").map (·.toString) | none
  let some shard := (shard.dropPrefix? "shard=").map (·.toString) | none
  let [i, n] := shard.splitOn "/" | none
  let (some i, some n) := (i.toNat?, n.toNat?) | none
  let h : Header := ⟨s!"{name} {v}", atoms, cases, space, i, n⟩
  unless i < n && h.render == line do none
  return h

def Header.owns (h : Header) (id : Nat) : Bool := id < h.cases && id % h.shards == h.index

def Header.fileName (h : Header) : String := s!"shard-{h.index}-of-{h.shards}.tsv"

/-- The last line recorded for one id. -/
structure Entry where
  verdict : Verdict
  expected : String
  line : String

/-- A shard log: its header, the identities it declares, and its lines by identity. -/
structure Log where
  header : Header
  identities : Array Identity := #[]
  /-- How many lines each identity key has. -/
  lines : Std.HashMap String Nat := {}
  /-- The last line of every id, by identity key and id. -/
  last : Std.HashMap (String × Nat) Entry := {}

/-- Parse a shard log of this harness's `version`. After the header, every line is an identity
declaration or a case line, `id, family, route, verdict, identity, expected, trace`, followed, when
the verdict is not `pass`, by the detail and the source (`lineFor`): seven fields on a `pass` line,
nine on any other. Refused: text without a final newline; a malformed or noncanonical header or
declaration; a header of another harness version (so every log written before `v5`, whose `pass`
lines carry no observation, is refused before its lines are read); an identity declared twice; a
case line with another number of fields, an id with a leading zero, an unknown verdict, a trace that
`ObservationTrace.parse?` refuses (on an `INFRA` line the trace must be `-`, and on no other line
may it be), an id outside the shard or an identity not declared above it; and a second line for an
id whose earlier line under the same identity was final. -/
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
  for l in lines.drop 1 do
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
    unless (if v == .infra then trace == "-" else (ObservationTrace.parse? trace).isSome) do
      throw s!"{path}: id {n}: malformed observation {trace.quote} for verdict {v.render}"
    unless header.owns n do throw s!"{path}: id {n} is not in shard {header.index}/{header.shards}"
    unless log.identities.any (·.key == key) do
      throw s!"{path}: id {n} recorded under the undeclared identity {key.quote}"
    if let some prior := log.last[(key, n)]? then
      if prior.verdict.final then throw s!"{path}: id {n} recorded again after a final verdict"
    log := { log with lines := log.lines.insert key (log.lines.getD key 0 + 1),
                      last := log.last.insert (key, n) ⟨v, e, l⟩ }
  return log

def readLog (path : FilePath) : IO Log := do
  IO.ofExcept (parseLog path.toString (← IO.FS.readFile path))

/-- The last line of every id recorded under `key`. -/
def Log.entries (log : Log) (key : String) : Std.HashMap Nat Entry :=
  log.last.fold (fun m (k, id) e => if k == key then m.insert id e else m) {}

/-- How many lines were recorded under identities other than `key`. -/
def Log.discarded (log : Log) (key : String) : Nat :=
  log.lines.fold (fun n k c => if k == key then n else n + c) 0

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
  unless ← path.pathExists do throw (IO.userError s!"nothing at {path}; {hint}")
  IO.FS.realPath path

/-- The builders the arguments name: `--builders DIR`, or else `--concrete` and `--unchecked`
(by default this workspace's builds). -/
def buildersOf (args : List String) : IO Builders := do
  if let some dir := flag args "--builders" then
    if (flag args "--concrete").isSome || (flag args "--unchecked").isSome then
      throw (IO.userError "--builders excludes --concrete and --unchecked")
    return .bundle (← existingPath dir "run the `bundle` subcommand")
  let concrete ← existingPath ((flag args "--concrete").getD ".lake/build/bin/concrete")
    "run `lake build concrete`"
  let unchecked ← existingPath ((flag args "--unchecked").getD
    (uncheckedProject / ".lake" / "build" / "bin" / "slice0-exhaustive-unchecked").toString)
    "run the `prepare` subcommand"
  return .paths concrete unchecked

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

/-- How a line records the specification's answer, or why the harness has none. -/
def expectedText : Except String Expected → String
  | .ok e => e.render
  | .error why => s!"harness {why.quote}"

/-- Stage `builders` (`stage`) and run the cases of shard `index/shards` that have no final line
under the stage's identity, appending to the shard's log in `logDir`. Lines of other identities are
not counted, so a changed binary, runtime closure or toolchain runs every case again. `hooks` observe
and schedule the workers (`Hooks`; `run` passes none). -/
def runShard (builders : Builders) (atoms index shards jobs seconds : Nat) (logDir : FilePath)
    (work? : Option FilePath) (hooks : Hooks := {}) : IO Outcome := do
  unless index < shards do throw (IO.userError "--shard I/N needs I < N")
  withStage builders fun staged => do
  let cfg := staged.config
  let identity := staged.identity
  let cases := enumerate atoms
  let header : Header := ⟨version, atoms, cases.size, hex (spaceHash cases), index, shards⟩
  IO.FS.createDirAll logDir
  let path := logDir / header.fileName
  let log ← openLog logDir header identity
  let prior := log.entries identity.key
  let discarded := log.discarded identity.key
  let ids := (List.range cases.size).filter header.owns |>.toArray
  -- The specification's answer for every id of the shard, compared with the recorded final lines.
  let mut expected : Std.HashMap Nat (Except String Expected) := {}
  for id in ids do
    let some c := cases[id]? | continue
    let e := expect c
    expected := expected.insert id e
    if let some entry := prior[id]? then
      if entry.verdict.final && entry.expected != expectedText e then
        throw (IO.userError s!"{path}: id {id} was recorded against {entry.expected.quote}, \
          the specification now answers {(expectedText e).quote}; use a fresh log directory")
  let todo := ids.filter fun id => !(prior[id]?.any (·.verdict.final))
  let work ← match work? with
    | some w => do IO.FS.createDirAll w; IO.FS.realPath w
    | none => IO.FS.createTempDir
  let ledger ← Std.Mutex.new ({ log := ← IO.FS.Handle.mk path .append } : Ledger)
  let entries ← IO.mkRef prior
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
      let (verdict, trace, detail) ← match answer with
        | .error _ => pure (Verdict.infra, "-", "-")
        | .ok answer => do
          try
            let o ← observe cfg dir c
            let trace ← IO.ofExcept o.trace
            pure (judge answer o, trace.render, o.render)
          catch err => pure (Verdict.infra, "-", (toString err).quote)
      let line := lineFor id c verdict identity.key e trace detail
      ledger.atomically do
        let l ← get
        l.log.putStrLn line
        l.log.flush
        if verdict == .infra && l.infra.isNone then set { l with infra := some line }
      hooks.recorded k id
      entries.modify fun m => m.insert id ⟨verdict, e, line⟩
  let tasks ← (List.range (max jobs 1)).mapM fun k => IO.asTask (worker k) .dedicated
  for t in tasks do IO.ofExcept t.get
  let elapsedMs := (← IO.monoMsNow) - start
  if work?.isNone then IO.FS.removeDirAll work
  let final ← entries.get
  let standing := ids.foldl (fun (s : Standing) id => s.add id final) {}
  let l ← ledger.atomically get
  return ⟨header, identity, ids, discarded, todo.size, min l.next todo.size, elapsedMs, standing, l.infra⟩

def run (args : List String) : IO UInt32 := do
  let some shard := flag args "--shard" | throw (IO.userError "run needs --shard I/N")
  let some log := flag args "--log" | throw (IO.userError "run needs --log DIR")
  let (index, shards) ← match shard.splitOn "/" with
    | [i, n] => match i.toNat?, n.toNat? with
      | some i, some n => pure (i, n)
      | _, _ => throw (IO.userError "--shard I/N")
    | _ => throw (IO.userError "--shard I/N")
  let o ← runShard (← buildersOf args) (← natFlag args "--atoms" defaultAtoms) index shards
    (← natFlag args "--jobs" 1) (← natFlag args "--seconds" 0) log (flag args "--work")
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
differ in anything but the shard index; a case count or space hash other than the current
enumeration's; two logs of one shard (a directory cannot hold two files of one name, so only a
caller that passes a list can reach this); a missing shard; no single identity to count (`key?`
chooses one; without it, the one identity with lines, or with no lines anywhere, the one declared
identity); and a counted line whose recorded expectation is not the specification's current answer
for its case (`expect`). Lines of other identities are not counted. -/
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
  let cases := enumerate f.atoms
  unless f.cases == cases.size do
    throw s!"the logs count {f.cases} cases; the enumeration at atoms={f.atoms} has {cases.size}"
  unless f.space == hex (spaceHash cases) do
    throw s!"the logs were written by another enumeration than the current one at atoms={f.atoms}"
  let missing := (List.range f.shards).filter (!byIndex.contains ·)
  unless missing.isEmpty do
    throw s!"{missing.length} of {f.shards} shard logs are missing, the first shard-{missing.head!}-of-{f.shards}.tsv"
  -- The identities, one per key, with their line counts over every log.
  let mut declared : Std.HashMap String Identity := {}
  let mut lines : Std.HashMap String Nat := {}
  for (_, log) in logs do
    for i in log.identities do declared := declared.insert i.key i
    for (k, n) in log.lines.toList do lines := lines.insert k (lines.getD k 0 + n)
  let key ← match key? with
    | some k => pure k
    | none => match (if lines.isEmpty then declared.keys else lines.keys) with
      | [k] => pure k
      | ks => throw s!"{ks.length} identities to choose from (--identity KEY): \
          {ks.map fun k => s!"{k} with {lines.getD k 0} lines"}"
  let some identity := declared[key]? | throw s!"no log declares the identity {key}"
  let entries : Std.HashMap Nat (Std.HashMap Nat Entry) :=
    byIndex.fold (fun m i (_, log) => m.insert i (log.entries key)) {}
  let mut standing : Standing := {}
  let mut owned : Std.HashMap Nat Nat := {}
  for c in cases, id in [0:cases.size] do
    let i := id % f.shards
    let name := ({ f with index := i }).fileName
    let shard := entries.getD i {}
    if let some e := shard[id]? then
      let now := expectedText (expect c)
      unless e.expected == now do
        throw s!"{name}: id {id} was recorded against {e.expected.quote}; the specification now answers {now.quote}"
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
  let some out := flag args "--out" | throw (IO.userError "bundle needs --out DIR")
  let out : FilePath := out
  if ← out.pathExists then throw (IO.userError s!"{out} exists; bundle writes a fresh directory")
  let manifest ← withStage (← buildersOf args) fun s => do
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
  let r ← IO.ofExcept (summarize (← readLogs dir) (flag args "--identity"))
  for s in r.shards do IO.println s
  IO.println r.identity.render
  if r.discarded > 0 then IO.println s!"discarded {r.discarded} lines recorded under other identities"
  IO.println s!"# {r.header.version} atoms={r.header.atoms} cases={r.header.cases} space={r.header.space} shards={r.header.shards}"
  r.standing.print
  return r.standing.status

/-- The stand-in image of `selftest`'s process controls, run by `lean --run`: it writes the file
named by its first argument to stderr, waits until the file named by its second exists, and then
exits with the status its third argument gives or, for a signal name, sends itself that signal. -/
def imageSource : String := "def main (args : List String) : IO UInt32 := do
  let [text, barrier, ending] := args | return 2
  let err ← IO.getStderr
  err.write (← IO.FS.readBinFile text)
  err.flush
  while !(← System.FilePath.pathExists barrier) do IO.sleep 1
  match ending.toNat? with
  | some n => return n.toUInt32
  | none =>
    let kill ← IO.Process.spawn { cmd := \"kill\", args := #[\"-\" ++ ending, toString (← IO.Process.getPID)] }
    discard kill.wait
    IO.sleep 60000
    return 3
"

/-- Positive and negative controls through the same route as `run`: the specification's answers
for five cases, their real observations, planted wrong answers on the expectation side, planted
faults on the observation side (each one field of a real observation changed), the process
endings `runProcess` must tell apart (a stand-in image that writes the trap line and exits 134
or dies by SIGABRT, alone and two at once), a process id that is another call's child (with one
spawner and with two), a later start time under a running child's binding, a builder that renames
itself, no child process left after the refused calls, and a build that exits 0 without images; the
enumeration's distinct source texts; through `stage` and `runShard`: resume under an unchanged and
a changed binary, a builder replaced at its path mid-run, a bundle's round trip, a tampered bundle
and a forged loader; and through `summarize`, on a fixture with two identities of different
coverage and conflicting verdicts: identity selection, a changed recorded expectation, and missing,
duplicate, miscounted and empty shard layouts, planted faults in a real `pass` line's trace, and a
`v4` log, which resume and `summary` refuse; through `runShard` again: a run stops at its first
`INFRA` line, two workers that both claimed a case and failed (the interleaving forced through
`Hooks`) claim no case after the first `INFRA` line and the run names that line, and every case at
atoms 3 (32,790, one process each) runs under a soft limit of 256 open descriptors without the count
of open descriptors growing. -/
def selftest (args : List String) : IO UInt32 := do
  let .paths concrete unchecked ← buildersOf args
    | throw (IO.userError "selftest takes --concrete and --unchecked, not --builders")
  let sources := Builders.paths concrete unchecked
  withStage sources fun staged => do
  let cfg := staged.config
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
    (exited.ending == .exited 134 && judge et (withImages exited) == .pass)
  let aborted ← standIn cfg.spawner open_ "ABRT"
  check s!"a stand-in image that writes the trap line and dies by SIGABRT is a mismatch: {aborted.summary}"
    (aborted.ending == .signaled 6 && aborted.stderr.data == trapBytes.data && judge et (withImages aborted) == .mismatch)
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
  -- binding sees it running, and with a later start time (the id taken by a process forked later)
  -- refuses it.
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
      let later ← (watch self "" b.token b.pid (some (toString ((b.start.toNat?.getD 0) + 1)))).toBaseIO
      reads.set (some (describe same, describe later)))) .dedicated
  let bindingUp ← await (return (← reads.get).isSome)
  IO.FS.writeFile barrier ""
  let bindingRun ← IO.ofExcept bindingTask.get
  let (same, later) := (← reads.get).getD ("not read", "not read")
  check s!"watch under a running child's binding sees it ({same}); under a later start time it refuses it \
    ({later}); the child {bindingRun.summary}"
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
  check s!"a build that exits 0 without images is a mismatch: {none_.render}" (judge ea none_ == .mismatch)
  -- A child that renames itself before `/proc` shows its token is refused, not judged: coreutils'
  -- multicall executable sets its name to its `argv[0]` (`prctl (PR_SET_NAME)`) as it starts.
  let truePath ← onPath "true"
  let renamed ← try pure s!"judged {(← observe { cfg with concrete := truePath } work ⟨.checked, accepted⟩).render}"
    catch e => pure (toString e)
  check s!"a builder that renames itself is refused: {renamed}" ((renamed.splitOn "it is not the child").length == 2)
  -- After the refused calls above (the two misread controls and the renamed builder), no child
  -- process of this one remains, and so none is a zombie: a refused call reaps its own child.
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
  let space := enumerate 3
  let texts := space.foldl (fun (s : Std.HashSet (String × String)) c =>
    s.insert (c.route.render, c.program.text)) {}
  check s!"each source text is enumerated once per route at atoms 3: {texts.size} texts, {space.size} cases"
    (texts.size == space.size)
  -- Runs through `runShard` on shard 0 (and 1) of 3340 at atoms 0 (four cases a shard).
  let atoms := 0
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
             lines := l.lines.filter fun k _ => k == a.identity.key,
             last := l.last.filter fun (k, _) _ => k == a.identity.key }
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
    ("the build's exit 0 under the wait status 65536 (beyond 16 bits)", { traceA0 with build := { b with wait := some 65536 } }.render),
    ("the build's exit 0 without a wait status", { traceA0 with build := { b with wait := none } }.render),
    ("the images' stdout digests in upper case", (mapImages fun t => { t with stdout := t.stdout.toUpper }).render),
    ("the images' stderr digests one digit short", (mapImages fun t => { t with stderr := t.stderr.drop 1 |>.toString }).render),
    ("no images after a build that exited 0", { traceA0 with images := [] }.render),
    ("the images in another order", { traceA0 with images := traceA0.images.reverse }.render),
    ("the build's exit status written 00", traceA0.render.replace "build=exited:0:" "build=exited:00:")]
  for (label, t) in plantedTraces do
    check s!"a pass line whose trace has {label} is refused" (refusedLog (withTrace t) "malformed observation")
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
  let fdAtoms := 3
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
  check s!"{fdRun.ran} cases (atoms {fdAtoms}) under a limit of 256 descriptors keep the count: \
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

/-- The entry point of `scripts/checks/compiler/slice0_exhaustive.lean`. -/
def main (args : List String) : IO UInt32 := do
  match args with
  | "count" :: rest => count rest
  | "show" :: rest => showCase rest
  | "prepare" :: rest => prepare rest
  | "bundle" :: rest => bundle rest
  | "run" :: rest => run rest
  | "summary" :: rest => summary rest
  | "selftest" :: rest => selftest rest
  | _ =>
    IO.eprintln "usage: slice0_exhaustive.lean count|show ID|prepare|bundle|run|summary DIR|selftest \
      (see ConcreteChecks/Exhaustive/Harness.lean)"
    return 2

end Exhaustive.Harness
