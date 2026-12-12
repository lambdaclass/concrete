import ConcreteChecks.NativeImage.IsaConformance
import ConcreteChecks.NativeImage.Corpus
import Concrete.CheckAnswer

/-!
# ISA-model conformance against a processor (ROADMAP R-0746, premise `P_isa_aarch64`)

Run from the repository root, inside `nix develop`. Like the census check, it is compiled as an
executable in its own workspace (`isa_conformance.toml`, beside a `workspace` link to the
repository):

    D=$(mktemp -d); ln -s "$PWD" $D/workspace; cp lean-toolchain $D/
    cp scripts/checks/compiler/isa_conformance.lean $D/Main.lean
    cp scripts/checks/compiler/isa_conformance.toml $D/lakefile.toml
    lake -d $D build && $D/.lake/build/bin/isa-conformance <mode> ...

Each mode reports its verdict on the answer channel (`Concrete.CheckAnswer`): 0 when every check
passed, 1 when one failed (a mismatch, a refused recording, a control that did not fire, a bad
schedule). An `IO` exception (a file that cannot be read, a process that cannot be spawned) is
no verdict: the gates read it as a tool failure.

Modes (the generator and vectors are `ConcreteChecks.NativeImage.IsaGenerator`, whose import closure
holds no module of the vendored model; the model, comparison and recording format are
`ConcreteChecks.NativeImage.IsaConformance`):

- `local [RECORDING]`: runs on any host. Derives the subset from the four aarch64-linux corpus
  images (`tests/golden/native_image/aarch64-linux/*.exe`, each required to have the SHA-256 the
  census golden records). Parses the recording (`tests/golden/native_image/isa-conformance-aarch64-linux.txt`)
  with `Recording.parse`, which accepts one canonical layout only: each seed's row declares a count
  `N`, and its vectors are exactly indices `0 .. N-1`. Replays it (`replay`): each recorded vector
  must be the vector its seed and index generate (same SHA-256), so each seed's recorded vectors are
  exactly those it generates at its declared count; each is run in the model and compared with the
  recorded run; each corpus image likewise. Every mismatch is printed with its seed, vector index
  and differences, and fails the check. Coverage is counted on the recorded vectors that agree:
  every form of the subset must be executed by one of their blocks in the model. Then the
  controls: a planted `subs` carry flip (`Mutation.subsCarry`) and a planted decoder bug refusing a
  legal logical immediate (`Mutation.refuseRotatedLogicalImm`, in the model's decoder) must each be
  reported, and exactly as their own difference (the decoder bug on exactly the recorded vectors
  whose block executes a word it refuses), and a generator filtering through the bugged decoder (`decoderFiltered`)
  must miss the bug on every vector it keeps (`decoderAdmissionControl`). On the committed
  recording, a fixed fixture whatever recording is replayed: hostile edits must each be refused by
  the parser with their own message (`recordingControls`), and Codex's round-2 probe (two vectors of
  seed 1, six of seed 2, with matching `seed` rows) must be refused for coverage alone
  (`coverageControl`).
- `record <out> <seed>... --count N [--runner CMD]`: runs vectors `0 .. N-1` of each seed and the
  corpus images on this processor (or under `CMD`, which then is the oracle, not hardware, and
  the file says so) and writes a recording in the format `local` replays.
- `hardware <seed>... --count N --fresh M [--runner CMD] [--out FILE]`: on an aarch64-linux
  processor (under `CMD` only to test this mode elsewhere: the `host` row then names an
  emulator), runs `N` vectors of each fixed seed and `M` vectors of a fresh random seed, and the
  corpus images, on the processor and in the model, and compares; prints the host (`uname -a`,
  `/proc/cpuinfo`'s CPU rows), seeds, vector counts, image digests and the time taken; every
  mismatch fails the run, and so does a subset form no agreeing vector's block executed. Both
  model controls run on the first 100 vectors of the first fixed seed. With `--out`, every run
  (with each image's SHA-256) is written as a recording when `Recording.parse` accepts the runs (a
  timed-out run is no observation: then no file is written, and the run is reported as a mismatch).
  A written file parses; `local` still applies its replay checks (mismatches, coverage, controls).
-/

open ConcreteChecks.NativeImage.IsaGenerator ConcreteChecks.NativeImage.IsaConformance
open Concrete.NativeImage Concrete.NativeImage.Arm64Fidelity
open ConcreteChecks.NativeImage.Corpus (imageRoot imageNames sha256)
open Concrete.CheckAnswer (Check fail require)

def ok {α : Type} : Except String α → Check α
  | .ok a => pure a
  | .error e => fail e

def corpusDir : System.FilePath := imageRoot / "aarch64-linux"
def censusGolden : System.FilePath := imageRoot / "census-aarch64-linux.txt"
def recording : System.FilePath := imageRoot / "isa-conformance-aarch64-linux.txt"

/-- The corpus images, each checked against the SHA-256 the census golden records for it. -/
def corpus : Check (List (String × ByteArray)) := do
  let golden ← IO.FS.lines censusGolden
  imageNames.mapM fun name => do
    let bytes ← IO.FS.readBinFile (corpusDir / s!"{name}.exe")
    let digest := sha256 bytes
    unless golden.any (·.startsWith s!"image {name} sha256={digest} ") do
      fail s!"{name}.exe: SHA-256 {digest} is not the census golden's"
    return (name, bytes)

/-- The forms of the subset the premise covers (the census forms other than the process-model
`svc #0` and UDF forms): each must be executed by some vector's block. -/
def isaForms (forms : List Form) : List String :=
  (formNames forms).filter fun f => !processClass (formClass f)

/-- The census forms of executed words. -/
def formsOf (words : List Nat) : List String :=
  words.foldl (fun acc w => match Census.AArch64.classify w with
    | some f => if acc.contains f then acc else f :: acc
    | none => acc) []

/-! ## Processor runs -/

/-- One process on this processor (under `runner`, if given), through the exhaustive harness's
runner (`Exhaustive.Harness.runProcess`: own session, deadline, ending from the zombie's raw wait
status): stdout, stderr, ending. -/
def runProcess (spawner : Exhaustive.Harness.Spawner) (runner : Option String)
    (path : System.FilePath) : IO HwRun := do
  let (cmd, args) := match runner with
    | some r => (r, #[path.toString])
    | none => (path.toString, #[])
  let r ← Exhaustive.Harness.runProcess spawner cmd args (path.parent.getD ".") 20000
  return ⟨r.stdout.toList, r.stderr.toList, r.ending⟩

/-- The line `qemu-user` writes to the emulated process's stderr when a signal kills it; the
emulator's own message, not process output. -/
def qemuSignalLine : String := "qemu: uncaught target signal "

/-- A run under an emulator `runner`, with a final stderr line that starts with `qemuSignalLine`
(the emulator's own message) removed. -/
def withoutRunnerMessage (r : HwRun) : HwRun :=
  -- The final line: the bytes after the last newline before the final newline.
  let body := r.stderr.dropLast
  let start := body.length - (body.reverse.takeWhile (· != 10)).length
  if r.stderr.getLast? == some 10 &&
      (body.drop start).take qemuSignalLine.utf8ByteSize == qemuSignalLine.toUTF8.toList then
    { r with stderr := r.stderr.take start }
  else r

/-- Where processes run: an absolute temporary directory, its spawner, and the runner. -/
structure Processor where
  dir : System.FilePath
  spawner : Exhaustive.Harness.Spawner
  runner : Option String

/-- Run `bytes` as an image: written to `dir/vector.exe`, made executable, run; under an emulator,
its own signal message removed. -/
def Processor.run (p : Processor) (bytes : ByteArray) : IO HwRun := do
  let path := p.dir / "vector.exe"
  IO.FS.writeBinFile path bytes
  IO.setAccessRights path { user := { read := true, write := true, execution := true } }
  let r ← runProcess p.spawner p.runner path
  return if p.runner.isSome then withoutRunnerMessage r else r

/-- Run `body` with a processor in a fresh temporary directory, removed afterwards whatever
`body` does. -/
def withProcessor {α : Type} (runner : Option String) (body : Processor → Check α) : Check α := do
  let dir ← IO.FS.realPath (← IO.FS.createTempDir)
  IO.FS.createDir (dir / "spawn")
  let p : Processor := ⟨dir, ← Exhaustive.Harness.Spawner.new (dir / "spawn"), runner⟩
  tryFinally (body p) (IO.FS.removeDirAll dir)

/-! ## Schedules -/

/-- The vectors a `record` or `hardware` run covers. -/
structure Schedule where
  seeds : List Nat
  count : Nat
  fresh : Nat
  runner : Option String
  out : Option String

/-- Parse `SEED... --count N [--fresh M] [--runner CMD] [--out FILE]`: at least one seed, each in
canonical decimal, below `2 ^ 64` and distinct; `--count` given, in `1 .. maxCount`; each option at
most once (tracked by name, whatever its value), and each followed by a value that does not start
with `--`; `--fresh` only when `fresh` (then required, in
`1 .. maxCount`); `--out` only when `out`. -/
def parseSchedule (args : List String) (fresh out : Bool) : Check Schedule := do
  let rec go : List String → List String → Schedule → Check Schedule
    | [], _, s => pure s
    | a :: rest, seen, s => do
      if a.startsWith "--" then
        match rest with
        | [] => fail s!"option {a} has no value"
        | v :: rest' =>
          if seen.contains a then fail s!"{a} is given twice"
          if v.startsWith "--" then fail s!"option {a} has no value (it is followed by {v})"
          let s ← match a with
            | "--count" => pure { s with count := ← ok (natField "--count" v) }
            | "--fresh" =>
              if fresh then pure { s with fresh := ← ok (natField "--fresh" v) }
              else fail "--fresh is not an option of this mode"
            | "--runner" => pure { s with runner := some v }
            | "--out" =>
              if out then pure { s with out := some v } else fail "--out is not an option of this mode"
            | _ => fail s!"unknown option {a}"
          go rest' (a :: seen) s
      else
        let seed ← ok (natField "seed" a)
        unless seed < 2 ^ 64 do fail s!"seed {seed} is not below 2^64"
        if s.seeds.contains seed then fail s!"seed {seed} is given twice"
        go rest seen { s with seeds := s.seeds ++ [seed] }
  let s ← go args [] ⟨[], 0, 0, none, none⟩
  if s.seeds.isEmpty then fail "no seed is given"
  unless 0 < s.count ∧ s.count ≤ maxCount do fail s!"--count must be given, in 1..{maxCount}"
  if fresh then unless 0 < s.fresh ∧ s.fresh ≤ maxCount do
    fail s!"--fresh must be given, in 1..{maxCount}"
  return s

/-- The schedule parser's refusals, each with its own message, and one accepted schedule. -/
def scheduleControls : Check Unit := do
  let cases : List (String × List String × Bool × String) := [
    ("an option followed by another option", ["1", "--count", "5", "--runner", "--out", "f"], true,
      "option --runner has no value (it is followed by --out)"),
    ("an option given twice", ["1", "--count", "0", "--count", "60"], false, "--count is given twice"),
    ("a seed given twice", ["1", "1", "--count", "5"], false, "seed 1 is given twice"),
    ("a seed with a leading zero", ["01", "--count", "5"], false, "seed `01` is not a canonical decimal number"),
    ("`--fresh` outside `hardware`", ["1", "--count", "5", "--fresh", "5"], false,
      "--fresh is not an option of this mode"),
    ("a final option without a value", ["1", "--count"], false, "option --count has no value"),
    ("no `--count`", ["1"], false, "--count must be given")]
  for (what, args, out, expected) in cases do
    let verdict : Except String Schedule ← (parseSchedule args false out).run
    match verdict with
    | .ok _ => fail s!"control: the schedule parser accepts {what}"
    | .error e =>
      unless e == expected || e.startsWith expected do fail s!"control: {what} is refused for another reason: {e}"
      IO.println s!"control: refused {what}: {e}"
  let s ← parseSchedule ["1", "2", "--count", "60", "--runner", "qemu-aarch64"] false false
  require (s.seeds == [1, 2] && s.count == 60 && s.runner == some "qemu-aarch64")
    "control: the schedule parser does not accept `1 2 --count 60 --runner qemu-aarch64`"

def report (name : String) (diffs : List String) : IO Unit := do
  IO.eprintln s!"MISMATCH {name}"
  for d in diffs do IO.eprintln s!"  {d}"

/-- The two model controls on vector `index` of `seed`, `g`, which the processor ran as `hw` and the
unmutated model agrees with (`model`), tallied in `(subs caught, bug vectors)`:
- `subsCarry` caught: the flipped model disagrees with `hw`;
- the decoder bug (`refuseRotatedLogicalImm`, planted in the model's decoder): on the same vector
  `g` (the generator cannot consult a decoder: `IsaGenerator`'s import closure holds none), the
  bugged model disagrees with `hw` exactly when the vector's block executes a word the bug refuses, and then only as a stuck model
  (`model: the epilogue is not reached`, `ending: model stuck`). -/
def controls (seed index : Nat) (g : Generated) (model : ModelRun) (hw : HwRun)
    (tally : Nat × Nat) : Check (Nat × Nat) := do
  let name := vectorName seed index
  let subs := !(compareVector (← ok (g.model .subsCarry)) hw).isEmpty
  let bug := compareVector (← ok (g.model .refuseRotatedLogicalImm)) hw
  let refused := model.executed.any refusedByBug
  unless bug.isEmpty != refused do
    fail s!"control: the planted decoder bug {if refused then "is not reported on" else "is reported without a refused word on"} {name}: {bug}"
  unless bug.all fun d => d.startsWith "model: the epilogue is not reached" || d.startsWith "ending: model stuck" do
    fail s!"control: the planted decoder bug is reported on {name} as other differences: {bug}"
  return (tally.1 + (if subs then 1 else 0), tally.2 + (if refused then 1 else 0))

/-- The controls' verdict over `n` vectors. -/
def controlVerdict (n : Nat) (tally : Nat × Nat) : Check Unit := do
  IO.println s!"control: the model with `subs` carry flipped mismatches {tally.1} of {n} vectors"
  IO.println s!"control: the model with the planted logical-immediate decoder bug mismatches {tally.2} of {n} vectors, exactly those that execute a refused word"
  require (tally.1 != 0) "control: the planted `subs` mutation went undetected"
  require (tally.2 != 0) "control: no vector executes a word the planted decoder bug refuses"

/-- Every form of the subset the premise covers occurs among the executed block words. -/
def requireCoverage (forms : List Form) (executed : List String) : Check Unit := do
  let missing := (isaForms forms).filter (!executed.contains ·)
  unless missing.isEmpty do fail s!"coverage: no agreeing vector's block executes the subset forms {missing}"
  IO.println s!"coverage: every one of the {(isaForms forms).length} subset forms is executed in some agreeing vector's block"

/-- `executed` with the census forms of `words` added. -/
def addForms (executed : List String) (words : List Nat) : List String :=
  (formsOf words).foldl (fun acc f => if acc.contains f then acc else f :: acc) executed

/-! ## Replay -/

/-- What replaying a recording's vectors gives. -/
structure Replay where
  vectors : Nat := 0
  mismatches : Nat := 0
  /-- The census forms the blocks of the agreeing vectors execute in the model. -/
  executed : List String := []
  tally : Nat × Nat := (0, 0)

/-- Replay the recorded vectors: each must be the vector its seed and index generate (same
SHA-256; `Recording.parse` has already required each seed's vectors to be indices `0 .. N-1` of
its declared count `N`), so the recorded set is exactly the set the declared seeds generate at
their declared counts. Each is run in the model and compared with its recorded run; a mismatch is
printed and counted; on an agreeing vector the controls run and its block's executed forms count
toward coverage. -/
def replay (forms : List Form) (rec_ : Recording) : Check Replay := do
  let mut r : Replay := {}
  for (seed, vs) in rec_.seeds do
    for (recd, i) in vs.zipIdx do
      let g ← ok (generated forms seed i)
      unless recd.digest == sha256 g.bytes do
        fail s!"{recd.name}: the recorded image is not the one seed {seed} index {i} generates (generator changed: record again)"
      let mr ← ok (g.model .none)
      let diffs := compareVector mr recd.run
      r := { r with vectors := r.vectors + 1 }
      if diffs.isEmpty then
        r := { r with tally := ← controls seed i g mr recd.run r.tally,
                      executed := addForms r.executed mr.executed }
      else
        r := { r with mismatches := r.mismatches + 1 }
        report s!"seed {seed} vector {i}" diffs
  return r

/-- `replay`, then coverage: every form of the subset is executed by the block of some agreeing
recorded vector. `local` accepts a recording's vectors through this alone. -/
def replayCovering (forms : List Form) (rec_ : Recording) : Check Replay := do
  let r ← replay forms rec_
  IO.println s!"replay: {r.vectors} recorded vectors (exactly those of seeds {rec_.seeds.map fun (s, vs) => (s, vs.length)} at their declared counts), {r.mismatches} mismatches"
  requireCoverage forms r.executed
  return r

/-! ## Decoder-admission and coverage controls -/

/-- What the decoder-bug control tells apart: a generator that filters through the decoder of the
model under test hides the planted decoder bug. Of the generator's vectors at the seeds and counts
`schedule`, those a decoder-filtering generator could emit (`decoderFiltered` under the bugged
decoder) must each run in the bugged model exactly as in the unmutated one, so no processor that
agrees with the unmutated model would report the bug on them; the filter must drop at least one
vector (it is not vacuous) and keep at least one. The generator's own vectors expose the bug
(`controls`, `controlVerdict`). -/
def decoderAdmissionControl (forms : List Form) (schedule : List (Nat × Nat)) : Check Unit := do
  let mut kept := 0
  let mut dropped := 0
  for (seed, count) in schedule do
    for i in [0:count] do
      let g ← ok (generated forms seed i)
      unless ← ok (decoderFiltered .refuseRotatedLogicalImm forms g) do
        dropped := dropped + 1
        continue
      let some obs := (← ok (g.model .none)).observation
        | fail s!"control: the unmutated model is stuck on {vectorName seed i}"
      let diffs := compareVector (← ok (g.model .refuseRotatedLogicalImm)) obs
      unless diffs.isEmpty do
        fail s!"control: {vectorName seed i}, which a generator filtering through the bugged decoder could emit, still exposes the bug ({diffs}): the decoder-bug control does not tell the two generators apart"
      kept := kept + 1
  require (dropped != 0) "control: a generator filtering through the bugged decoder drops none of the vectors"
  require (kept != 0) "control: a generator filtering through the bugged decoder keeps none of the vectors"
  IO.println s!"control: a generator filtering through the model's decoder keeps {kept} of {kept + dropped} vectors, and on each the model with the planted decoder bug runs as the unmutated model: under such a generator the bug is never reported"

/-- Codex's round-2 coverage probe, on the committed recording `text` (seeds 1 and 2): seed 1 cut
to its first two vectors and seed 2 to its first six, the `seed` rows declaring those counts.
The cut recording parses, every vector is the one its seed generates and agrees, so only coverage
can refuse it: `replayCovering`, `local`'s acceptance of a recording's vectors, must refuse it
for coverage. -/
def coverageControl (forms : List Form) (text : String) : Check Unit := do
  let r ← ok (Recording.parse imageNames text)
  let [(1, v1), (2, v2)] := r.seeds | fail "controls: the committed recording does not hold seeds 1 and 2"
  let cut : Recording := { r with seeds := [(1, v1.take 2), (2, v2.take 6)] }
  let cut ← ok (Recording.parse imageNames cut.render)
  let rp ← replay forms cut
  unless rp.mismatches = 0 do fail "control: the cut recording mismatches, so coverage is not what refuses it"
  let verdict : Except String Replay ← (replayCovering forms cut).run
  match verdict with
  | .ok _ => fail "control: replay accepts the coverage of two vectors of seed 1 and six of seed 2"
  | .error e =>
    unless e.startsWith "coverage:" do fail s!"control: the cut recording is refused for another reason: {e}"
    IO.println s!"control: refused two vectors of seed 1 and six of seed 2 ({rp.vectors} agreeing vectors): {e}"

/-! ## Recording controls -/

/-- Each hostile edit of the recording `text` (`Recording.parse`'s refusals) must be refused with
its own message. Each edit changes one row (or adds one), so each case isolates one rule. -/
def recordingControls (text : String) : Check Unit := do
  let lines := (text.splitOn "\n").dropLast
  let seedRows := lines.filter (·.startsWith "seed ")
  let runRows := lines.filter (·.startsWith "run ")
  let [_, s1, _, n1] := (seedRows.headD "").splitOn " " | fail "controls: no seed row"
  let [_, _, _, n2] := (seedRows.getD 1 "").splitOn " " | fail "controls: the recording needs two seeds"
  let some run0 := runRows.head? | fail "controls: no run row"
  let [_, name0, e0, _, err0] := run0.splitOn " " | fail "controls: malformed first run row"
  let n1' ← ok (natField "count" n1)
  let edit (old new : String) : String :=
    "\n".intercalate (lines.map fun l => if l == old then new else l) ++ "\n"
  let cases : List (String × String × String) := [
    ("the second seed's row renamed to the first seed (its vectors twice)",
      edit (seedRows.getD 1 "") s!"seed {s1} count {n2}", "is declared twice"),
    ("a count that is not a number", edit (seedRows.headD "") s!"seed {s1} count BOGUS",
      "count `BOGUS` is not a canonical decimal number"),
    ("a seed with a leading zero", edit (seedRows.headD "") s!"seed 0{s1} count {n1}",
      s!"seed `0{s1}` is not a canonical decimal number"),
    ("a count lowered by one (a vector left unreferenced)",
      edit (seedRows.headD "") s!"seed {s1} count {n1' - 1}", "expected the `elf` row of answer-lcb"),
    ("a count raised by one (a vector missing)",
      edit (seedRows.headD "") s!"seed {s1} count {n1' + 1}", s!"expected the `elf` row of {vectorName (← ok (natField "seed" s1)) n1'}"),
    ("a run row duplicated at the end", text ++ (runRows.getLastD "") ++ "\n",
      "unexpected row after the corpus images"),
    ("an empty stdout field", edit run0 s!"run {name0} {e0}  {err0}", "byte field `` is neither"),
    ("an uppercase stdout field", edit run0 s!"run {name0} {e0} AB {err0}", "byte field `AB` is neither"),
    ("a timed-out run", edit run0 s!"run {name0} timeout - {err0}", "exit status `timeout` is not a canonical"),
    ("an exit status of 256", edit run0 s!"run {name0} 256 - {err0}", "exit status 256 is out of range"),
    ("an unknown row after the header", edit (seedRows.headD "") s!"unknown\n{seedRows.headD ""}",
      "declares no seed"),
    ("no final newline", text.dropEnd 1 |>.toString, "does not end with a newline")]
  for (what, bad, expected) in cases do
    match Recording.parse imageNames bad with
    | .ok _ => fail s!"control: the recording parser accepts {what}"
    | .error e =>
      unless (e.splitOn expected).length > 1 do
        fail s!"control: {what} is refused for another reason: {e}"
      IO.println s!"control: refused {what}: {e.take 120}"

/-- The premise's one exclusion that records a model disagreement (`nonCanonicalRotation`) still
names one: `and w0, w0, #0x55555555` written with `immr = 2` (element size 2, so `immr` bit 1 is
above it) is a legal encoding (`logicalImmAllocated`) that the vendored decoder refuses. When the
decoder accepts it, the exclusion is stale and this probe fails. -/
def exclusionProbe : Check Unit := do
  let w : Nat := 0x1202f000
  require (logicalImmAllocated w && nonCanonicalRotation w && !allocated "logical.imm" w)
    "probe: the non-canonical rotation word is not the excluded legal encoding"
  require (Arm64.decode (BitVec.ofNat 32 w)).isNone
    "probe: the vendored decoder now decodes a non-canonical rotation: drop the premise's exclusion"
  IO.println s!"probe: the vendored decoder refuses the legal non-canonical rotation {Census.AArch64.hex8 w} (excluded from the premise)"

/-! ## Modes -/

def hostLines (runner : Option String) : IO (List String) := do
  match runner with
  | some r => return [s!"host oracle {r} (an emulator, not a processor)"]
  | none =>
    let u ← IO.Process.output { cmd := "uname", args := #["-a"] }
    let cpu ← (IO.FS.lines "/proc/cpuinfo").toBaseIO
    let rows := match cpu with
      | .ok ls => (ls.filter fun (l : String) => ["CPU implementer", "CPU architecture",
          "CPU variant", "CPU part", "CPU revision", "model name"].any fun (p : String) => l.startsWith p).toList.eraseDups
      | .error _ => []
    return s!"host uname {u.stdout.trimAscii}" :: rows.map fun (r : String) => s!"host cpuinfo {r.replace "\t" ""}"

def recordingHeader (runner : Option String) (mode : String) : IO (List String) := do
  let note := if runner.isSome then
      ["# The oracle is an emulator: its own final `qemu: uncaught target signal` stderr line is removed."]
    else []
  return [s!"# Recorded runs for scripts/checks/compiler/isa_conformance.lean `local` (R-0746).",
    s!"# Written by its `{mode}` mode; `host` rows name the machine that ran them."] ++ note ++
    (← hostLines runner)

def record (out : String) (args : List String) : Check Unit := do
  let sched ← parseSchedule args false false
  let images ← corpus
  let forms ← ok (subsetOf (images.map (·.2)))
  let header ← recordingHeader sched.runner "record"
  let rec_ ← withProcessor sched.runner fun p => do
    let observed (name : String) (bytes : ByteArray) : Check Recorded := do
      let r ← p.run bytes
      match r.ending with
      | .timedOut | .missing => fail s!"{name}: the processor gave no observation ({r.ending.render})"
      | _ => return ⟨name, sha256 bytes, r⟩
    let mut seeds : List (Nat × List Recorded) := []
    for seed in sched.seeds do
      let mut vs : List Recorded := []
      for i in [0:sched.count] do
        vs := vs ++ [← observed (vectorName seed i) (← ok (generated forms seed i)).bytes]
      seeds := seeds ++ [(seed, vs)]
    let imgs ← images.mapM fun (name, bytes) => observed name bytes
    return (⟨header, seeds, imgs⟩ : Recording)
  IO.FS.writeFile out rec_.render
  IO.println s!"recorded {sched.seeds.length * sched.count} vectors and {images.length} images in {out}"

def localMode (path : System.FilePath) : Check Unit := do
  let images ← corpus
  let forms ← ok (subsetOf (images.map (·.2)))
  IO.println s!"subset: {forms.length} census forms from {images.length} corpus images, {(isaForms forms).length} of them in the premise's subset"
  let text ← IO.FS.readFile path
  let rec_ ← ok (Recording.parse imageNames text)
  for l in rec_.header.filter (·.startsWith "host ") do IO.println s!"recording {l}"
  let rp ← replayCovering forms rec_
  let mut mismatches := rp.mismatches
  for ((name, bytes), r) in images.zip rec_.images do
    unless r.digest == sha256 bytes do fail s!"{name}: recorded for other bytes"
    let diffs := compareImage (← ok (modelRun .none bytes none)) r.run
    unless diffs.isEmpty do
      mismatches := mismatches + 1
      report s!"corpus {name}" diffs
  IO.println s!"replay: {images.length} corpus images, {mismatches} mismatches in all"
  controlVerdict rp.vectors rp.tally
  decoderAdmissionControl forms (rec_.seeds.map fun (s, vs) => (s, vs.length))
  -- The first recorded vector isolates the `subs` control: it is reported as a `C` difference and
  -- nothing else; and one flipped byte of the recorded `X0` as an `x0` difference only.
  let some (seed, r0 :: _) := rec_.seeds.head? | fail "the recording has no vectors"
  let g ← ok (generated forms seed 0)
  let flipped := compareVector (← ok (g.model .subsCarry)) r0.run
  IO.println s!"control sample (seed {seed} vector 0, `subs` carry flipped): {flipped}"
  unless !flipped.isEmpty && flipped.all (·.startsWith "C:") do
    fail "control: the planted mutation is not reported as exactly a C difference"
  let hw := r0.run
  let x0 := hw.stdout.length - dumpSize + windowSize
  let planted := { hw with stdout := hw.stdout.set x0 (hw.stdout[x0]! ^^^ 1) }
  let caught := compareVector (← ok (g.model .none)) planted
  IO.println s!"control sample (seed {seed} vector 0, recorded x0 bit flipped): {caught}"
  unless !caught.isEmpty && caught.all (·.startsWith "x0:") do
    fail "control: a flipped recorded x0 byte is not reported as exactly an x0 difference"
  -- The parser and coverage controls edit a fixed fixture, the committed recording, whatever
  -- recording was replayed.
  let committed ← IO.FS.readFile recording
  recordingControls committed
  scheduleControls
  coverageControl forms committed
  exclusionProbe
  require (mismatches = 0) s!"{mismatches} mismatches"

def hardware (args : List String) : Check Unit := do
  let start ← IO.monoMsNow
  let sched ← parseSchedule args true true
  -- A fresh seed below 2^64, distinct from the fixed ones.
  let mut fresh := 0
  repeat
    fresh := (← IO.getRandomBytes 8).foldl (fun acc b => 256 * acc + b.toNat) 0
    unless sched.seeds.contains fresh do break
  let images ← corpus
  let forms ← ok (subsetOf (images.map (·.2)))
  let header ← recordingHeader sched.runner "hardware"
  for l in header.filter (·.startsWith "host ") do IO.println l
  for (name, bytes) in images do IO.println s!"image {name} sha256={sha256 bytes}"
  IO.println s!"subset forms={forms.length} premise forms={(isaForms forms).length}"
  let schedule := sched.seeds.map (·, sched.count) ++ [(fresh, sched.fresh)]
  let (mismatches, tally, firstRuns, executed, rec_) ← withProcessor sched.runner fun p => do
    let mut mismatches := 0
    let mut tally := (0, 0)
    let mut firstRuns := 0
    let mut executed : List String := []
    let mut seeds : List (Nat × List Recorded) := []
    for (seed, n) in schedule do
      IO.println s!"seed {seed} count {n}{if seed == fresh then " (fresh)" else ""}"
      let mut vs : List Recorded := []
      for i in [0:n] do
        let g ← ok (generated forms seed i)
        let hw ← p.run g.bytes
        if sched.out.isSome then vs := vs ++ [⟨vectorName seed i, sha256 g.bytes, hw⟩]
        let mr ← ok (g.model .none)
        let diffs := compareVector mr hw
        if !diffs.isEmpty then
          mismatches := mismatches + 1
          report s!"seed {seed} vector {i}" diffs
        else
          executed := addForms executed mr.executed
          if sched.seeds.head? == some seed && i < 100 then
            firstRuns := firstRuns + 1
            tally ← controls seed i g mr hw tally
      seeds := seeds ++ [(seed, vs)]
    let mut imgs : List Recorded := []
    for (name, bytes) in images do
      let hw ← p.run bytes
      imgs := imgs ++ [⟨name, sha256 bytes, hw⟩]
      let diffs := compareImage (← ok (modelRun .none bytes none)) hw
      unless diffs.isEmpty do
        mismatches := mismatches + 1
        report s!"corpus {name}" diffs
    return (mismatches, tally, firstRuns, executed, (⟨header, seeds, imgs⟩ : Recording))
  if let some out := sched.out then
    -- Only runs `Recording.parse` accepts are written (a parseable recording; `local` still requires
    -- zero mismatches, coverage and its controls): a run that is no observation (a timeout) has no
    -- row in the format, so no file is written, and is reported above as a mismatch.
    match Recording.parse imageNames rec_.render with
    | .ok _ =>
      IO.FS.writeFile out rec_.render
      IO.println s!"wrote every run, with each image's SHA-256, to {out}"
    | .error e => IO.println s!"wrote no recording to {out}: the runs do not parse as a recording ({e})"
  let total := sched.seeds.length * sched.count + sched.fresh
  IO.println s!"vectors={total} images={images.length} mismatches={mismatches} seconds={((← IO.monoMsNow) - start) / 1000}"
  requireCoverage forms executed
  controlVerdict firstRuns tally
  require (mismatches = 0) s!"{mismatches} mismatches"

def main (args : List String) : IO UInt32 :=
  Concrete.CheckAnswer.check do
    match args with
    | ["local"] => localMode recording
    | ["local", path] => localMode path
    | "record" :: out :: rest => record out rest
    | "hardware" :: rest => hardware rest
    | _ => fail "usage: isa-conformance local [RECORDING] | record OUT SEED... --count N [--runner CMD] | hardware SEED... --count N --fresh M [--runner CMD] [--out FILE]"
