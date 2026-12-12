import ConcreteChecks.NativeImage.IsaConformance
import Concrete.Artifact.Sha256

/-!
# ISA-model conformance against a processor (ROADMAP R-0746, premise `P_isa_aarch64`)

Run from the repository root, inside `nix develop`. Like the census check, it is compiled as an
executable in its own workspace (`isa_conformance.toml`, beside a `workspace` link to the
repository):

    D=$(mktemp -d); ln -s "$PWD" $D/workspace; cp lean-toolchain $D/
    cp scripts/checks/compiler/isa_conformance.lean $D/Main.lean
    cp scripts/checks/compiler/isa_conformance.toml $D/lakefile.toml
    lake -d $D build && $D/.lake/build/bin/isa-conformance <mode> ...

Modes (the generator, vectors, model and comparison are `ConcreteChecks.NativeImage.IsaConformance`):

- `local [RECORDING]`: runs on any host. Derives the subset from the four aarch64-linux corpus images
  (`tests/golden/native_image/aarch64-linux/*.exe`, each required to have the SHA-256 the census
  golden records), checks the generator (every word in the subset, every subset form generated,
  each vector regenerated identically, each image accepted by the reader with an admissible
  launch), then replays the recorded processor runs of `tests/golden/native_image/isa-conformance-aarch64-linux.txt`:
  each recorded vector is regenerated (its image must have the recorded SHA-256), run in the model
  and compared with the recorded run; each corpus image likewise. Every mismatch is printed with
  its seed, vector index and differences, and fails the check. Then the control: the same
  comparison with one instruction's semantics flipped in the model (`Mutation.subsCarry`) must
  report a mismatch on the recorded vectors.
- `record <out> <seed>... --count N [--runner CMD]`: runs vectors `0 .. N-1` of each seed and the
  corpus images on this processor (or under `CMD`, which then is the oracle, not hardware, and
  the file says so) and writes a recording in the format `local` replays.
- `hardware <seed>... --count N --fresh M [--runner CMD]`: on an aarch64-linux processor (under
  `CMD` only to test this mode elsewhere: the `host` row then names an emulator), runs `N` vectors of each
  fixed seed and `M` vectors of a fresh random seed, and the corpus images, on the processor and in
  the model, and compares; prints the host (`uname -a`, `/proc/cpuinfo`'s CPU rows), seeds,
  vector counts, image digests and the time taken; every mismatch fails the run. The mutation
  control then runs on the first fixed seed's processor results.
-/

open ConcreteChecks.NativeImage.IsaConformance
open Concrete.NativeImage

def fail {α : Type} (message : String) : IO α := throw (IO.userError message)

def sha256 (b : ByteArray) : String :=
  match Concrete.Artifact.Sha256.hash b with
  | some d => hexBytes d.toList
  | none => "too-large"

def ok {α : Type} : Except String α → IO α
  | .ok a => pure a
  | .error e => fail e

def corpusNames : List String := ["answer-lcb", "answer-llvm", "trap-lcb", "trap-llvm"]
def corpusDir : System.FilePath := "tests/golden/native_image/aarch64-linux"
def censusGolden : System.FilePath := "tests/golden/native_image/census-aarch64-linux.txt"
def recording : System.FilePath := "tests/golden/native_image/isa-conformance-aarch64-linux.txt"

/-- The corpus images, each checked against the SHA-256 the census golden records for it. -/
def corpus : IO (List (String × ByteArray)) := do
  let golden ← IO.FS.lines censusGolden
  corpusNames.mapM fun name => do
    let bytes ← IO.FS.readBinFile (corpusDir / s!"{name}.exe")
    let digest := sha256 bytes
    unless golden.any (·.startsWith s!"image {name} sha256={digest} ") do
      fail s!"{name}.exe: SHA-256 {digest} is not the census golden's"
    return (name, bytes)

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

/-- Run `bytes` as an image: written to `dir/vector.exe` (`dir` absolute), made executable, run. -/
def runBytes (spawner : Exhaustive.Harness.Spawner) (runner : Option String) (dir : System.FilePath)
    (bytes : ByteArray) : IO HwRun := do
  let path := dir / "vector.exe"
  IO.FS.writeBinFile path bytes
  IO.setAccessRights path { user := { read := true, write := true, execution := true } }
  runProcess spawner runner path

/-- An absolute temporary directory with a spawner directory inside it. -/
def workDir : IO (System.FilePath × Exhaustive.Harness.Spawner) := do
  let dir ← IO.FS.realPath (← IO.FS.createTempDir)
  IO.FS.createDir (dir / "spawn")
  return (dir, ← Exhaustive.Harness.Spawner.new (dir / "spawn"))

def vectorName (seed index : Nat) : String := s!"vec-{seed}-{index}"

/-- The model's differences from `hw` on vector `index` of `seed` (under mutation `m`). -/
def checkVector (forms : List Form) (m : Mutation) (seed index : Nat) (hw : HwRun) :
    Except String (List String) := do
  let v ← generate forms seed index
  let bytes ← v.elf forms
  let mr ← modelRun m bytes (some (← v.epilogueAt forms))
  return compareVector mr hw

def report (name : String) (diffs : List String) : IO Unit := do
  IO.eprintln s!"MISMATCH {name}"
  for d in diffs do IO.eprintln s!"  {d}"

def parseSeeds (args : List String) : IO (List Nat × Nat × Nat × Option String) := do
  let rec go : List String → List Nat → Nat → Nat → Option String → IO (List Nat × Nat × Nat × Option String)
    | [], seeds, n, f, r => pure (seeds.reverse, n, f, r)
    | "--count" :: n :: rest, seeds, _, f, r => do go rest seeds (← (n.toNat?).getDM (fail "bad --count")) f r
    | "--fresh" :: n :: rest, seeds, c, _, r => do go rest seeds c (← (n.toNat?).getDM (fail "bad --fresh")) r
    | "--runner" :: cmd :: rest, seeds, c, f, _ => go rest seeds c f (some cmd)
    | s :: rest, seeds, c, f, r => do go rest ((← (s.toNat?).getDM (fail s!"bad seed {s}")) :: seeds) c f r
  go args [] 0 0 none

/-! ## Generator checks -/

/-- Every subset form occurs in the vectors, every vector regenerates identically, and every image
is accepted with an admissible launch and reaches its epilogue in the model. -/
def generatorChecks (forms : List Form) (seeds : List Nat) (count : Nat) : IO Unit := do
  let mut seen : List String := []
  for seed in seeds do
    for i in [0:count] do
      let v ← ok (generate forms seed i)
      let code ← ok (v.code forms)
      let again ← ok (generate forms seed i)
      unless (← ok (again.elf forms)) == (← ok (v.elf forms)) do
        fail s!"{vectorName seed i}: regeneration differs"
      for w in code do
        if let some f := Census.AArch64.classify w then
          unless seen.contains f do seen := f :: seen
      let mr ← ok (modelRun .none (← ok (v.elf forms)) (some (← ok (v.epilogueAt forms))))
      if mr.atEpilogue.isNone then fail s!"{vectorName seed i}: the model does not reach the epilogue"
  for f in forms do
    unless seen.contains f.name do fail s!"generator: no vector contains the subset form `{f.name}`"
  IO.println s!"generator: {seeds.length * count} vectors, all words in the subset, all {forms.length} forms generated"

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

def record (out : String) (args : List String) : IO UInt32 := do
  let (seeds, count, _, runner) ← parseSeeds args
  let images ← corpus
  let forms ← ok (subsetOf (images.map (·.2)))
  let (dir, spawner) ← workDir
  let clean (r : HwRun) : HwRun := if runner.isSome then withoutRunnerMessage r else r
  let note := if runner.isSome then
      ["# The oracle is an emulator: its own final `qemu: uncaught target signal` stderr line is removed."]
    else []
  let mut lines := ["# Recorded runs for scripts/checks/compiler/isa_conformance.lean `local` (R-0746).",
    "# Written by its `record` mode; `host` rows name the machine that ran them."] ++ note ++
    (← hostLines runner)
  for seed in seeds do
    lines := lines ++ [s!"seed {seed} count {count}"]
    for i in [0:count] do
      let v ← ok (generate forms seed i)
      let bytes ← ok (v.elf forms)
      lines := lines ++ [s!"elf {vectorName seed i} {sha256 bytes}",
        (clean (← runBytes spawner runner dir bytes)).render (vectorName seed i)]
  for (name, bytes) in images do
    lines := lines ++ [s!"elf {name} {sha256 bytes}", (clean (← runBytes spawner runner dir bytes)).render name]
  IO.FS.writeFile out ("\n".intercalate lines ++ "\n")
  IO.FS.removeDirAll dir
  IO.println s!"recorded {seeds.length * count} vectors and {images.length} images in {out}"
  return 0

def localMode (recording : System.FilePath) : IO UInt32 := do
  let images ← corpus
  let forms ← ok (subsetOf (images.map (·.2)))
  IO.println s!"subset: {forms.length} census forms from {images.length} corpus images"
  let lines ← IO.FS.lines recording
  let mut digests : List (String × String) := []
  let mut runs : List (String × HwRun) := []
  let mut seeds : List (Nat × Nat) := []
  for line in lines do
    match line.splitOn " " with
    | ["elf", name, d] => digests := digests ++ [(name, d)]
    | ["seed", s, "count", n] => seeds := seeds ++ [(s.toNat!, n.toNat!)]
    | "run" :: _ => match HwRun.parse line with
      | some r => runs := runs ++ [r]
      | none => fail s!"malformed recording row: {line}"
    | _ => unless line.startsWith "#" || line.startsWith "host " || line.isEmpty do
        fail s!"malformed recording row: {line}"
  for l in lines.filter (·.startsWith "host ") do IO.println s!"recording {l}"
  generatorChecks forms (seeds.map (·.1)) (seeds.foldl (fun m (_, n) => max m n) 0 |> min 50)
  let mut mismatches := 0
  let mut vectors := 0
  let mut mutated := 0
  for (seed, count) in seeds do
    for i in [0:count] do
      let name := vectorName seed i
      let some hw := runs.lookup name | fail s!"{name}: no recorded run"
      let bytes ← ok ((← ok (generate forms seed i)).elf forms)
      unless digests.lookup name == some (sha256 bytes) do
        fail s!"{name}: the generated image differs from the recorded one (generator changed: record again)"
      let diffs ← ok (checkVector forms .none seed i hw)
      vectors := vectors + 1
      unless diffs.isEmpty do
        mismatches := mismatches + 1
        report s!"seed {seed} vector {i}" diffs
      if !(← ok (checkVector forms .subsCarry seed i hw)).isEmpty then mutated := mutated + 1
  for (name, bytes) in images do
    let some hw := runs.lookup name | fail s!"{name}: no recorded run"
    unless digests.lookup name == some (sha256 bytes) do fail s!"{name}: recorded for other bytes"
    let diffs := compareImage (← ok (modelRun .none bytes none)) hw
    unless diffs.isEmpty do
      mismatches := mismatches + 1
      report s!"corpus {name}" diffs
  IO.println s!"replay: {vectors} recorded vectors and {images.length} corpus images, {mismatches} mismatches"
  IO.println s!"control: the model with `subs` carry flipped mismatches {mutated} of {vectors} vectors"
  if mutated = 0 then fail "control: the planted mutation went undetected"
  -- The first recorded vector isolates each control: the mutation is reported as a `C` difference
  -- and nothing else, and one flipped byte of the recorded `X0` as an `x0` difference only.
  let some (seed, _) := seeds.head? | fail "the recording has no vectors"
  let some hw := runs.lookup (vectorName seed 0) | fail "no recorded run of the first vector"
  let flipped := ← ok (checkVector forms .subsCarry seed 0 hw)
  IO.println s!"control sample (seed {seed} vector 0, `subs` carry flipped): {flipped}"
  unless !flipped.isEmpty && flipped.all (·.startsWith "C:") do
    fail "control: the planted mutation is not reported as exactly a C difference"
  let x0 := hw.stdout.length - dumpSize + windowSize
  let planted := { hw with stdout := hw.stdout.set x0 (hw.stdout[x0]! ^^^ 1) }
  let caught := ← ok (checkVector forms .none seed 0 planted)
  IO.println s!"control sample (seed {seed} vector 0, recorded x0 bit flipped): {caught}"
  unless !caught.isEmpty && caught.all (·.startsWith "x0:") do
    fail "control: a flipped recorded x0 byte is not reported as exactly an x0 difference"
  return if mismatches = 0 then 0 else 1

def hardware (args : List String) : IO UInt32 := do
  let start ← IO.monoMsNow
  let (fixed, count, freshCount, runner) ← parseSeeds args
  let fresh := (← IO.getRandomBytes 4).foldl (fun acc b => 256 * acc + b.toNat) 0
  let images ← corpus
  let forms ← ok (subsetOf (images.map (·.2)))
  for l in ← hostLines runner do IO.println l
  for (name, bytes) in images do IO.println s!"image {name} sha256={sha256 bytes}"
  IO.println s!"subset forms={forms.length}"
  let (dir, spawner) ← workDir
  let clean (r : HwRun) : HwRun := if runner.isSome then withoutRunnerMessage r else r
  let mut mismatches := 0
  let mut mutated := 0
  let mut firstRuns := 0
  for (seed, n) in fixed.map (·, count) ++ [(fresh, freshCount)] do
    IO.println s!"seed {seed} count {n}{if seed == fresh && n == freshCount then " (fresh)" else ""}"
    for i in [0:n] do
      let v ← ok (generate forms seed i)
      let hw := clean (← runBytes spawner runner dir (← ok (v.elf forms)))
      let diffs ← ok (checkVector forms .none seed i hw)
      unless diffs.isEmpty do
        mismatches := mismatches + 1
        report s!"seed {seed} vector {i}" diffs
      if fixed.head? == some seed && i < 100 then
        firstRuns := firstRuns + 1
        if !(← ok (checkVector forms .subsCarry seed i hw)).isEmpty then mutated := mutated + 1
  for (name, bytes) in images do
    let diffs := compareImage (← ok (modelRun .none bytes none)) (clean (← runBytes spawner runner dir bytes))
    unless diffs.isEmpty do
      mismatches := mismatches + 1
      report s!"corpus {name}" diffs
  IO.FS.removeDirAll dir
  let total := fixed.length * count + freshCount
  IO.println s!"vectors={total} images={images.length} mismatches={mismatches} seconds={((← IO.monoMsNow) - start) / 1000}"
  IO.println s!"control: the model with `subs` carry flipped mismatches {mutated} of {firstRuns} vectors"
  if firstRuns > 0 && mutated = 0 then fail "control: the planted mutation went undetected"
  return if mismatches = 0 then 0 else 1

def main (args : List String) : IO UInt32 := do
  match args with
  | ["local"] => localMode recording
  | ["local", path] => localMode path
  | "record" :: out :: rest => record out rest
  | "hardware" :: rest => hardware rest
  | _ => fail "usage: isa-conformance local [RECORDING] | record OUT SEED... --count N [--runner CMD] | hardware SEED... --count N --fresh M [--runner CMD]"
