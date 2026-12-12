import Concrete.NativeImage.Arm64Run
import Concrete.NativeImage.Arm64Fidelity
import ConcreteChecks.NativeImage.IsaGenerator
import ConcreteChecks.NativeImage.EntryControls
import ConcreteChecks.NativeImage.Corpus
import ConcreteChecks.Exhaustive.Harness

/-!
# Differential conformance of the vendored AArch64 model against a processor (R-0746)

Test tooling for premise `P_isa_aarch64` (`Concrete.NativeImage.Arm64Fidelity`): nothing here is
trusted by a theorem, and agreement is test evidence, never a proof.

**The vectors** are the generator's (`ConcreteChecks.NativeImage.IsaGenerator`, which documents
the subset, the free bits of each form, the admission rule and the vector layout). That module's
import closure holds no module of the vendored model, which the import fidelity gate checks
(`scripts/checks/compiler/import_fidelity_isolated.tsv`): generation cannot consult the model's
decoder, so a word the model's decoder refuses is generated all the same, and its vector is a
mismatch. The behavioural check of the same property is the planted decoder bug
(`Mutation.refuseRotatedLogicalImm`, planted in the model's decoder): it must be reported on the
recorded vectors, exactly those whose block executes a word it refuses, while a generator that
filters through the model's decoder (`decoderFiltered`) keeps only vectors on which it is not
reported.

**The model side** runs the checker's own route on the vector's bytes: the ELF reader
(`Elf64.parse`), the launch (`LinuxEntry.launch` under `EntryControls.armLaunch`, which must be
admissible), `Arm64Svc.ofEntry`, then `Arm64Run.next` under `.full` (`modelRun`: `Arm64Run.nextWith`
under the mutation's decoder, and `Arm64Run.next` is `nextWith Arm64.decode` by definition), recording
the covered state (`Arm64Fidelity.observe`) and the window bytes when the program counter first
reaches the epilogue, the block words executed before it (coverage is counted on executed block
words), and the process's stdout, stderr and end. The processor's observation is the process's
stdout (the bytes the block wrote, then the window and the dump) and end. `PC` is not compared as
a value: the model's run must reach the epilogue's address (an epilogue-reachability check), and the
state there is compared with the processor's dump, written by the epilogue (a final-state
comparison). A wrong branch inside the block that reconverges before the epilogue with the same
final state is not detected. `compareVector` (and `compareImage` for a corpus image) reports each
difference by component (registers, flags, `SP`, window bytes, bytes written before the dump,
stderr, termination). The planted mutations (`Mutation`) run the same comparison with the model
altered: each must report a mismatch.

**Recordings** (`Recording`) have one canonical layout, which `Recording.parse` enforces.
-/

namespace ConcreteChecks.NativeImage.IsaConformance

open Arm64
open Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.Arm64Svc
open Concrete.NativeImage.Arm64Run Concrete.NativeImage.Arm64Fidelity
open ConcreteChecks.NativeImage.IsaGenerator
open ConcreteChecks.NativeImage.Corpus (hexBytes)

/-! ## Planted changes of the model -/

/-- A planted change of the model, for the controls. -/
inductive Mutation where
  | none
  /-- After a flag-setting subtraction (`subs`, `cmp`), `C` is inverted. -/
  | subsCarry
  /-- A decoder bug, planted in the model's decoder (`Mutation.decode`): it refuses every
  logical-immediate word with a nonzero rotation (`immr ≠ 0`), a legal encoding of the subset. -/
  | refuseRotatedLogicalImm
  deriving DecidableEq, Repr

def isSubs : Instr → Bool
  | .addSubImm _ .SUBS .. | .addSubShift _ .SUBS .. | .addSubExt _ .SUBS .. => true
  | _ => false

/-- The words the planted decoder bug refuses (`refuseRotatedLogicalImm`). -/
def refusedByBug (w : Nat) : Bool :=
  ((Census.AArch64.classify w).map formClass) == some "logical.imm" && Census.AArch64.bits w 21 16 != 0

/-- The model's decoder under a mutation: the vendored `Arm64.decode`, except that the planted
decoder bug refuses the words `refusedByBug` names. -/
def Mutation.decode : Mutation → BitVec 32 → Option Instr
  | .refuseRotatedLogicalImm, w => if refusedByBug w.toNat then Option.none else Arm64.decode w
  | _, w => Arm64.decode w

/-- Whether a decoder-filtering generator could emit the generated vector `g`: every code word of it
in the premise's subset is decoded by the decoder of model `m`. Among the generator's vectors,
these are the ones a generator that never emits a subset word the model's decoder refuses can
emit (round 1's generator dropped candidates the vendored decoder refused). For the decoder-bug
control only; it never selects recorded vectors. -/
def decoderFiltered (m : Mutation) (forms : List Form) (g : Generated) : Except String Bool := do
  let code ← g.v.code forms
  return code.all fun w =>
    !inSubset (formNames forms) (BitVec.ofNat 32 w) || (m.decode (BitVec.ofNat 32 w)).isSome


/-! ## The model side -/

/-- How a process ended: the exhaustive harness's ending (`Exhaustive.Harness.Ending`, read from
the zombie's raw wait status, so an exit with status 134 and death by `SIGABRT` differ). -/
abbrev Ending := Exhaustive.Harness.Ending

/-- The model's step: `Arm64Run.nextWith` under `.full` with the mutation's decoder
(`Mutation.decode`; for `.none` the vendored decoder, so the step is `Arm64Run.next`), and, under `subsCarry`, `C` inverted after a `subs`. -/
def step (m : Mutation) (s : State) : Option State :=
  match nextWith m.decode aarch64Linux.pageSize .full s, m with
  | some t, .subsCarry =>
    match fetch s with
    | some w => match Arm64.decode w with
      | some i => if isSubs i then some { t with pstate := { t.pstate with c := !t.pstate.c } } else some t
      | none => some t
    | none => some t
  | r, _ => r

/-- From `s`, steps of `step m` until `stop` holds, at most `fuel`: the state reached, the words
executed at a program counter `track` selects (in reverse order), and why the run stopped before
`stop` held, if it did. -/
def runUntil (m : Mutation) (stop : State → Bool) (track : Nat → Bool) :
    Nat → State → List Nat → State × List Nat × Option String
  | 0, s, ws => (s, ws, if stop s then none else some "out of fuel")
  | fuel + 1, s, ws =>
    if stop s then (s, ws, none)
    else match step m s with
      | some t =>
        let ws := if track s.pc.toNat then ((fetch s).map (·.toNat)).toList ++ ws else ws
        runUntil m stop track fuel t ws
      | none => (s, ws, some s!"no step at pc {Census.hex s.pc.toNat}, status {reprStr s.status}")

/-- What the model observes of one run. -/
structure ModelRun where
  /-- The covered state and window bytes when the program counter first reaches the epilogue
  (`none` for a corpus image, or when the run never reaches it). -/
  atEpilogue : Option (Observed × List UInt8)
  /-- The block words the model executed before the epilogue, in order (empty for a corpus
  image). -/
  executed : List Nat
  stdout : List UInt8
  stderr : List UInt8
  /-- How the run ended, or why the model stopped otherwise (an exception status, no step, no
  fuel). -/
  ending : Except String Ending

def bytesOf (l : List (BitVec 8)) : List UInt8 := l.map UInt8.ofBitVec

def endingOf (s : State) : Except String Ending :=
  match s.status with
  | .Exited code => pure (.exited (Syscall.exitStatus code.toNat))
  | .Signaled sig => pure (.signaled sig.toNat)
  | st => throw (reprStr st)

def vdso0 : BitVec 64 → BitVec 8 := fun _ => 0#8

/-- The model's run of an image from its launch under `EntryControls.armLaunch`, through the
checker's route: the reader, the launch (required admissible), `ofEntry`, then `step m` to a
stopped state, observing where the program counter first reaches `epilogue`, if given, and the
block words executed before it. -/
def modelRun (m : Mutation) (bytes : ByteArray) (epilogue : Option Nat) (fuel : Nat := 100000) :
    Except String ModelRun := do
  let img ← (parse aarch64Linux bytes).mapError (s!"the reader refuses the image: {repr ·}")
  let l := ConcreteChecks.NativeImage.EntryControls.armLaunch [0x76]
  unless decide (LinuxEntry.Admissible .aarch64 aarch64Linux img.headers l) do
    throw "the launch is not admissible for the image"
  let s0 := ofEntry (LinuxEntry.launch img .aarch64 l) vdso0
  let (s1, atEpilogue, executed) := match epilogue with
    | some e =>
      let (s, ws, why) := runUntil m (fun s => s.pc.toNat == e || stopped s)
        (fun pc => blockStart ≤ pc && pc < e) fuel s0 []
      if why.isNone && !stopped s then
        (s, some (observe s, (readBytes s.mem dataBase windowSize).getD []), ws.reverse)
      else (s, none, ws.reverse)
    | none => (s0, none, [])
  let (t, _, why) := runUntil m stopped (fun _ => false) fuel s1 []
  let ending := match why with
    | some w => throw w
    | none => endingOf t
  return ⟨atEpilogue, executed, bytesOf t.stdoutBytes, bytesOf t.stderrBytes, ending⟩

/-- The model's run of a generated vector, observed at its epilogue. -/
def _root_.ConcreteChecks.NativeImage.IsaGenerator.Generated.model (g : Generated) (m : Mutation) :
    Except String ModelRun :=
  modelRun m g.bytes (some g.epilogue)

/-! ## Comparison -/

/-- The dump bytes the epilogue writes for an observation and window. -/
def dumpOf (o : Observed) (window : List UInt8) : List UInt8 :=
  let flag (b : Bool) := if b then 1 else 0
  let (n, z, c, v) := o.nzcv
  window ++ (o.x.map (·.toNat) ++ [o.sp.toNat, flag n, flag z, flag c, flag v]).flatMap (le 8)

def leNat (bs : List UInt8) : Nat := bs.foldr (fun b acc => b.toNat + 256 * acc) 0

/-- The components in which a dump (window, then 36 words) differs from the model's. -/
def dumpDiff (model hw : List UInt8) : List String := Id.run do
  let names := (List.range 31).map (s!"x{·}") ++ ["sp", "N", "Z", "C", "V"]
  let mut out : List String := []
  for i in [0:windowSize] do
    if model[i]? != hw[i]? then
      out := out ++ [s!"mem[{Census.hex (dataBase + i)}]: model={(model[i]?.map (hexBytes [·])).getD "-"} hw={(hw[i]?.map (hexBytes [·])).getD "-"}"]
  for (name, k) in names.zipIdx do
    let off := windowSize + 8 * k
    let mv := model.extract off (off + 8)
    let hv := hw.extract off (off + 8)
    if mv != hv then
      out := out ++ [s!"{name}: model={Census.hex (leNat mv)} hw={if hv.length = 8 then Census.hex (leNat hv) else "missing"}"]
  return out

/-- What a processor observed of one process: its stdout, stderr and ending. -/
structure HwRun where
  stdout : List UInt8
  stderr : List UInt8
  ending : Ending

/-- A model run as a process observation, the shape a processor gives (`none` when the model is
stuck). -/
def ModelRun.observation (mr : ModelRun) : Option HwRun :=
  match mr.ending with
  | .ok e => some ⟨mr.stdout, mr.stderr, e⟩
  | .error _ => none

/-- The difference between the model's ending and a processor's, if any. -/
def endingDiff (model : Except String Ending) (hw : Ending) : List String :=
  match model with
  | .ok e => if e == hw then [] else [s!"ending: model={e.render} hw={hw.render}"]
  | .error why => [s!"ending: model stuck ({why}) hw={hw.render}"]

/-- The differences between the model's run of a vector and a processor's: empty iff they agree.
The model's own stdout must end with the dump of its observation at the epilogue (a harness
check). -/
def compareVector (mr : ModelRun) (hw : HwRun) : List String := Id.run do
  let mut out : List String := []
  match mr.atEpilogue with
  | none => out := out ++ ["model: the epilogue is not reached"]
  | some (o, window) =>
    let d := dumpOf o window
    unless mr.stdout.drop (mr.stdout.length - d.length) == d do
      out := out ++ ["harness: the model's dump is not its observation at the epilogue"]
    let pre := mr.stdout.take (mr.stdout.length - d.length)
    let hwPre := hw.stdout.take (hw.stdout.length - d.length)
    if hw.stdout.length < d.length then
      out := out ++ [s!"hw: stdout has {hw.stdout.length} bytes, fewer than the {d.length}-byte dump"]
    else
      if pre != hwPre then
        out := out ++ [s!"block writes: model={hexBytes pre} hw={hexBytes hwPre}"]
      out := out ++ dumpDiff d (hw.stdout.drop (hw.stdout.length - d.length))
  if mr.stderr != hw.stderr then
    out := out ++ [s!"stderr: model={hexBytes mr.stderr} hw={hexBytes hw.stderr}"]
  return out ++ endingDiff mr.ending hw.ending

/-- The differences between the model's run of a corpus image and a processor's. -/
def compareImage (mr : ModelRun) (hw : HwRun) : List String :=
  (if mr.stdout != hw.stdout then [s!"stdout: model={hexBytes mr.stdout} hw={hexBytes hw.stdout}"] else []) ++
  (if mr.stderr != hw.stderr then [s!"stderr: model={hexBytes mr.stderr} hw={hexBytes hw.stderr}"] else []) ++
  endingDiff mr.ending hw.ending

/-! ## Recordings -/

/-- One recorded processor run: `run <name> <ending> <stdout hex> <stderr hex>` (`-` for no bytes),
the ending as `Exhaustive.Harness.Ending.render` writes it (`N` for an exit status, `signalN`). -/
def HwRun.render (name : String) (r : HwRun) : String :=
  s!"run {name} {r.ending.render} {if r.stdout.isEmpty then "-" else hexBytes r.stdout} {if r.stderr.isEmpty then "-" else hexBytes r.stderr}"

/-- A number field in canonical decimal (no sign, separator or leading zero). -/
def natField (what s : String) : Except String Nat :=
  match s.toNat? with
  | some n => if toString n == s then pure n else throw s!"{what} `{s}` is not a canonical decimal number"
  | none => throw s!"{what} `{s}` is not a canonical decimal number"

def hexDigit? (c : Char) : Option Nat :=
  if '0' ≤ c ∧ c ≤ '9' then some (c.toNat - '0'.toNat)
  else if 'a' ≤ c ∧ c ≤ 'f' then some (c.toNat - 'a'.toNat + 10) else none

/-- A byte field: `-` for no bytes, else nonempty lowercase hexadecimal of even length. -/
def unhex (s : String) : Except String (List UInt8) :=
  if s == "-" then pure [] else
  let rec go : List Char → Option (List UInt8)
    | [] => some []
    | a :: b :: rest => do
      let hi ← hexDigit? a
      let lo ← hexDigit? b
      return UInt8.ofNat (16 * hi + lo) :: (← go rest)
    | [_] => none
  match (if s.isEmpty then none else go s.toList) with
  | some bs => pure bs
  | none => throw s!"byte field `{s}` is neither `-` nor nonempty lowercase hexadecimal of even length"

/-- Parse a `run` row: its name and the recorded run. Only an exit status below 256 or a signal
1..64 is an observation (a timed-out or missing run is refused); the row must be the rendering of
what it parses to. -/
def HwRun.parse (line : String) : Except String (String × HwRun) := do
  let [tag, name, e, out, err] := line.splitOn " " | throw s!"malformed run row: {line}"
  unless tag == "run" do throw s!"malformed run row: {line}"
  let ending ← if e.startsWith "signal" then do
      let n ← natField "signal" (e.drop 6).toString
      unless 1 ≤ n ∧ n ≤ 64 do throw s!"signal {n} is out of range: {line}"
      pure (Exhaustive.Harness.Ending.signaled n)
    else do
      let n ← natField "exit status" e
      unless n < 256 do throw s!"exit status {n} is out of range: {line}"
      pure (Exhaustive.Harness.Ending.exited n)
  let r : HwRun := ⟨← unhex out, ← unhex err, ending⟩
  unless r.render name == line do throw s!"run row not in canonical form: {line}"
  return (name, r)

def vectorName (seed index : Nat) : String := s!"vec-{seed}-{index}"

/-- One recorded image: its name, the SHA-256 of the bytes run, and the processor's run. -/
structure Recorded where
  name : String
  digest : String
  run : HwRun

def Recorded.render (r : Recorded) : List String := [s!"elf {r.name} {r.digest}", r.run.render r.name]

/-- A recording, in its only accepted layout: header rows (`# ` comments and `host ` rows, at
least one `host`), then each seed's row `seed S count N` followed by vectors `vec-S-0` ..
`vec-S-(N-1)` in order, then the corpus images in their fixed order; each image an `elf NAME
SHA256` row then its `run NAME ...` row. -/
structure Recording where
  header : List String
  seeds : List (Nat × List Recorded)
  images : List Recorded

def Recording.render (r : Recording) : String :=
  "\n".intercalate (r.header ++ r.seeds.flatMap (fun (s, vs) =>
    s!"seed {s} count {vs.length}" :: vs.flatMap Recorded.render) ++
    r.images.flatMap Recorded.render) ++ "\n"

/-- The largest vector count a `seed` row may declare. -/
def maxCount : Nat := 1000000

/-- The `elf` and `run` rows of `name` at the head of `rows`. -/
def recordedOf (name : String) : List String → Except String (Recorded × List String)
  | e :: r :: rest => do
    let digest ← match e.splitOn " " with
      | ["elf", n, d] =>
        unless n == name do throw s!"expected the `elf` row of {name}, found: {e}"
        unless d.length == 64 && d.all (fun c => (hexDigit? c).isSome) do
          throw s!"digest of {name} is not 64 lowercase hexadecimal digits: {e}"
        pure d
      | _ => throw s!"expected the `elf` row of {name}, found: {e}"
    let (n, run) ← HwRun.parse r
    unless n == name do throw s!"expected the `run` row of {name}, found: {r}"
    return (⟨name, digest, run⟩, rest)
  | _ => throw s!"the recording ends before the rows of {name}"

/-- Parse a recording whose corpus images are `images`, in order. Refuses any other layout: an
unknown, stray, duplicated or misplaced row, a seed declared twice or not below `2 ^ 64` (the
generator reads seeds modulo `2 ^ 64`), a count of 0 or above `maxCount`, a number not in canonical
decimal, two rows recording the same image bytes, and any text that is not the rendering of what
it parses to. -/
def Recording.parse (images : List String) (text : String) : Except String Recording := do
  unless text.endsWith "\n" do throw "the recording does not end with a newline"
  let lines := (text.splitOn "\n").dropLast
  let header := lines.takeWhile fun l => l.startsWith "# " || l.startsWith "host "
  unless header.any (·.startsWith "host ") do throw "the recording has no `host` row"
  let mut rest := lines.drop header.length
  let mut seeds : List (Nat × List Recorded) := []
  while rest.head?.any (·.startsWith "seed ") do
    let row := rest.headD ""
    let ["seed", s, "count", c] := row.splitOn " " | throw s!"malformed seed row: {row}"
    let seed ← natField "seed" s
    let count ← natField "count" c
    unless seed < 2 ^ 64 do throw s!"seed {seed} is not below 2^64: {row}"
    if seeds.any (·.1 == seed) then throw s!"seed {seed} is declared twice: {row}"
    unless 0 < count ∧ count ≤ maxCount do throw s!"count {count} is not in 1..{maxCount}: {row}"
    rest := rest.tail
    let mut vs : List Recorded := []
    for i in [0:count] do
      let (r, more) ← recordedOf (vectorName seed i) rest
      vs := vs ++ [r]
      rest := more
    seeds := seeds ++ [(seed, vs)]
  if seeds.isEmpty then throw s!"the recording declares no seed (first row after the header: {rest.headD "end of file"})"
  let mut recorded : List Recorded := []
  for name in images do
    let (r, more) ← recordedOf name rest
    recorded := recorded ++ [r]
    rest := more
  if let some row := rest.head? then throw s!"unexpected row after the corpus images: {row}"
  let r : Recording := ⟨header, seeds, recorded⟩
  let all := r.seeds.flatMap (·.2) ++ r.images
  for (x, k) in all.zipIdx do
    if let some y := (all.drop (k + 1)).find? (·.digest == x.digest) then
      throw s!"{x.name} and {y.name} record the same image bytes ({x.digest})"
  unless r.render == text do throw "the recording is not in canonical form"
  return r

end ConcreteChecks.NativeImage.IsaConformance
