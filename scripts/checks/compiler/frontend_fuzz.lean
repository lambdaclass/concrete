import Concrete.Driver.Bytes
import Concrete.Memory.Evaluate
import Concrete.CheckAnswer

/-!
# Slice 0 front-end fuzzing (R-0760)

A seeded, bounded campaign over the bytes one `concrete build` reads (`Driver.BuildBytes`). It is a
test, not a proof: it qualifies the native front end and finds bugs.

**Inputs.** A Lean-only generator (splitmix64 from the seed) produces source files, manifests and
paths. Every campaign starts with a fixed prefix: each mutator applied once to three production
fixtures of `tests/slice0` (`prefixFixtures`, read at run time; the others seed the corpus), so
every category below runs whatever the seed.
The seeded tail picks an input from the corpus, applies one to three mutators, and adds the result
to the corpus when it reaches an outcome class no earlier input reached (the refusal's rule and
stage, or acceptance): the campaign is guided by outcome classes, not by code coverage, which a
Lean-only harness cannot observe. Mutators: whitespace (space, tab, LF, CR, CRLF, VT, FF), line
and block comments (including unterminated), LF→CRLF, a byte-order mark (leading and inside),
NUL, valid two-, three- and four-byte UTF-8, overlong encodings, surrogates, truncated sequences
(inside and at the end), invalid and unexpected continuation bytes, code points above U+10FFFF
and the bytes F5–FF, overlong digit runs (up to and past the scanner's digit limit), truncation,
byte flips, deletions and duplications, deep parenthesis nesting, very long inputs, and uniform
random bytes. Manifests are mutated from a valid one with the same byte mutators; paths are
mutated from production paths with path-specific bytes (`/`, `\`, `.`, `..`, controls, spaces,
non-ASCII and UTF-8 sequences).

**Comparisons, per input.**

1. Front end against the kernel-evaluable front end, on both routes: the run of the registered
   chain from the bytes (`Driver.carriers`, which runs the registered parser) and the same chain
   with the parser run taken from the certified sparse engine (`Driver.KernelEval.runSparse`, the
   function kernel controls evaluate) agree: the same `Refusal` value (rule ID, location and
   detail), or both accept and decode the same surface program.
2. On acceptance, the outcome: the spec's source semantics on the decoded program
   (`Slice0Source.eval`) and the compiler's Memory evaluation of the run's carrier give the same
   exit status or both trap.
3. Paths: path admission (`SourcePath.parse`) accepts exactly the paths the specification's
   independent byte rules accept (`SourcePath.Reference.Valid`).
4. With `--concrete PATH`, the native executable: for up to `--native N` inputs the front end
   refuses, `PATH build main.con -o out` in a fresh directory holding the input (and its manifest)
   exits with the refusal's exit code and writes exactly its rendered diagnostic on stderr. An
   accepted input would run the native toolchain, so the native leg covers refusals only.
5. Time: every input finishes within `--case-ms` milliseconds (a hang or a resource blowup fails
   the campaign and prints the input).

**Planted control.** After the campaign, the same seed runs once more with the native side
reading the source through `plantOverlong`, which decodes the overlong two-byte sequences
`C0 xx`/`C1 xx` as the ASCII byte they encode (an acceptance of malformed UTF-8). The campaign
must report a disagreement, and every disagreement it reports must be on an input holding such
a sequence, so the control fails only because of the planted acceptance.

**Records.** The run prints its seed, case counts, corpus size, outcome classes, the slowest case
and the native-leg count. A disagreement prints the input's bytes in hex and the two verdicts;
it is a finding to file in `ISSUES.tsv`.

Usage, from the repository root inside `nix develop`:

```
lake lean scripts/checks/compiler/frontend_fuzz.lean -- --run scripts/checks/compiler/frontend_fuzz.lean \
  [--seed S] [--cases N] [--case-ms MS] [--concrete PATH] [--native N]
```
-/

open Concrete Concrete.Driver Concrete.Interfaces
open ConcreteSpec.Core (SourcePath SourceText)
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

namespace FrontendFuzz

/-! ## Generator -/

/-- splitmix64. -/
structure Rng where
  state : UInt64

def Rng.next (r : Rng) : UInt64 × Rng :=
  let s := r.state + 0x9E3779B97F4A7C15
  let z := (s ^^^ (s >>> 30)) * 0xBF58476D1CE4E5B9
  let z := (z ^^^ (z >>> 27)) * 0x94D049BB133111EB
  (z ^^^ (z >>> 31), ⟨s⟩)

/-- A value below `n` (0 when `n` is 0). -/
def Rng.below (r : Rng) (n : Nat) : Nat × Rng :=
  let (x, r) := r.next
  (if n == 0 then 0 else x.toNat % n, r)

def Rng.pick {α : Type} [Inhabited α] (r : Rng) (xs : Array α) : α × Rng :=
  let (i, r) := r.below xs.size
  (xs[i]!, r)

abbrev Bytes := Array UInt8

def utf8 (s : String) : Bytes := s.toUTF8.data

def insertAt (b : Bytes) (i : Nat) (x : Bytes) : Bytes :=
  b.extract 0 i ++ x ++ b.extract i b.size

/-- The byte sequences each mutator category inserts. -/
def whitespaceSeqs : Array Bytes := #[utf8 " ", utf8 "\t", utf8 "\n", utf8 "\r\n", utf8 "\r", #[0x0B], #[0x0C]]
def commentsSeqs : Array Bytes :=
  #[utf8 "// c\n", utf8 "/* c */", utf8 "/* /* nested */ */", utf8 "/* unterminated", utf8 "//", utf8 "/"]
def bom : Bytes := #[0xEF, 0xBB, 0xBF]
def validUtf8Seqs : Array Bytes := #[#[0xC3, 0xA9], #[0xE2, 0x82, 0xAC], #[0xF0, 0x9F, 0x98, 0x80], #[0xC2, 0xA0]]
def overlongSeqs : Array Bytes := #[#[0xC0, 0xAF], #[0xC1, 0xBF], #[0xC0, 0x80], #[0xE0, 0x80, 0xAF], #[0xF0, 0x80, 0x80, 0xAF]]
def surrogatesSeqs : Array Bytes := #[#[0xED, 0xA0, 0x80], #[0xED, 0xBF, 0xBF]]
def truncatedSeqs : Array Bytes := #[#[0xC3], #[0xE2, 0x82], #[0xF0, 0x9F, 0x98]]
def invalidContinuationSeqs : Array Bytes := #[#[0xC3, 0x28], #[0xE2, 0x28, 0xA1], #[0xF0, 0x28, 0x8C, 0x28]]
def unexpectedContinuationSeqs : Array Bytes := #[#[0x80], #[0xBF]]
def tooLargeSeqs : Array Bytes := #[#[0xF4, 0x90, 0x80, 0x80], #[0xF5, 0x80, 0x80, 0x80], #[0xFE], #[0xFF]]

/-- The mutators. Each is total on every input, including the empty one. -/
inductive Mutator where
  | whitespace | comment | crlf | bomLeading | bomInside | nul | unicode | overlong | surrogate
  | truncatedInside | truncatedEnd | invalidContinuation | unexpectedContinuation | tooLarge
  | digits | truncate | flip | delete | duplicate | nesting | long | random
  deriving Repr, Inhabited, BEq

def Mutator.all : Array Mutator :=
  #[.whitespace, .comment, .crlf, .bomLeading, .bomInside, .nul, .unicode, .overlong, .surrogate,
    .truncatedInside, .truncatedEnd, .invalidContinuation, .unexpectedContinuation, .tooLarge,
    .digits, .truncate, .flip, .delete, .duplicate, .nesting, .long, .random]

def Mutator.name (m : Mutator) : String := ((reprStr m).splitOn ".").getLast!

/-- Insert `x` at a random offset of `b`. -/
def insertRandom (r : Rng) (b : Bytes) (x : Bytes) : Bytes × Rng :=
  let (i, r) := r.below (b.size + 1)
  (insertAt b i x, r)

def Mutator.apply (m : Mutator) (r : Rng) (b : Bytes) : Bytes × Rng :=
  match m with
  | .whitespace => let (x, r) := r.pick whitespaceSeqs; insertRandom r b x
  | .comment => let (x, r) := r.pick commentsSeqs; insertRandom r b x
  | .crlf => (b.foldl (fun acc c => if c == 0x0A then acc.push 0x0D |>.push 0x0A else acc.push c) #[], r)
  | .bomLeading => (bom ++ b, r)
  | .bomInside => insertRandom r b bom
  | .nul => insertRandom r b #[0]
  | .unicode => let (x, r) := r.pick validUtf8Seqs; insertRandom r b x
  | .overlong => let (x, r) := r.pick overlongSeqs; insertRandom r b x
  | .surrogate => let (x, r) := r.pick surrogatesSeqs; insertRandom r b x
  | .truncatedInside => let (x, r) := r.pick truncatedSeqs; insertRandom r b x
  | .truncatedEnd => let (x, r) := r.pick truncatedSeqs; (b ++ x, r)
  | .invalidContinuation => let (x, r) := r.pick invalidContinuationSeqs; insertRandom r b x
  | .unexpectedContinuation => let (x, r) := r.pick unexpectedContinuationSeqs; insertRandom r b x
  | .tooLarge => let (x, r) := r.pick tooLargeSeqs; insertRandom r b x
  | .digits =>
    let (n, r) := r.pick #[2, 3, 20, 1023, 1024, 1025]
    let (d, r) := r.pick #[utf8 "0", utf8 "9", utf8 "1"]
    insertRandom r b ((List.replicate n d).foldl (· ++ ·) #[])
  | .truncate => let (i, r) := r.below (b.size + 1); (b.extract 0 i, r)
  | .flip =>
    if b.isEmpty then (b, r) else
    let (i, r) := r.below b.size
    let (x, r) := r.below 256
    (b.set! i x.toUInt8, r)
  | .delete =>
    if b.isEmpty then (b, r) else
    let (i, r) := r.below b.size
    (b.extract 0 i ++ b.extract (i + 1) b.size, r)
  | .duplicate =>
    let (i, r) := r.below (b.size + 1)
    let (j, r) := r.below (b.size + 1)
    let (lo, hi) := (min i j, max i j)
    (insertAt b hi (b.extract lo hi), r)
  | .nesting =>
    let (d, r) := r.pick #[8, 64, 512]
    let opens := (List.replicate d (utf8 "(")).foldl (· ++ ·) #[]
    let closes := (List.replicate d (utf8 ")")).foldl (· ++ ·) #[]
    (utf8 "fn main() -> u8 { return " ++ opens ++ utf8 "1" ++ closes ++ utf8 "; }\n", r)
  | .long =>
    let (n, r) := r.pick #[1024, 16384]
    let (k, r) := r.below 2
    if k == 0 then
      (b ++ utf8 "// " ++ (List.replicate n (0x61 : UInt8)).toArray ++ utf8 "\n", r)
    else
      let stmts := (List.range (n / 64)).foldl (fun acc i =>
        acc ++ utf8 s!"let x{i}: u8 = 1; ") #[]
      (utf8 "fn main() -> u8 { " ++ stmts ++ utf8 "return 0; }\n", r)
  | .random =>
    let (n, r) := r.below 65
    (List.range n).foldl (fun (acc, r) _ => let (x, r) := r.below 256; (acc.push x.toUInt8, r)) (#[], r)

/-! ## Verdicts -/

abbrev target : Backend.LCB.Target := .x86_64Linux

/-- What one side does with an input on a route. -/
inductive Verdict where
  | refused (refusal : Refusal)
  | accepted (program : String) (outcome : String)
  | noVerdict (why : String)

instance : BEq Verdict where
  beq
    | .refused a, .refused b => a == b
    | .accepted p o, .accepted q u => p == q && o == u
    | .noVerdict a, .noVerdict b => a == b
    | _, _ => false

def Verdict.render : Verdict → String
  | .refused r => s!"refused (exit {r.exitCode}) {r.render}"
  | .accepted p o => s!"accepted {o}: {p}"
  | .noVerdict why => s!"no verdict: {why}"

/-- The outcome class an input reaches, for the corpus guidance. -/
def Verdict.cls : Verdict → String
  | .refused r => (r.render.splitOn " [rule ").getD 1 r.code |>.takeWhile (· != ',') |>.toString
  | .accepted _ _ => "accepted"
  | .noVerdict _ => "no verdict"

def programOf (tree : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)) :
    Option ConcreteSpec.Surface0.Program :=
  match cast (sliceGrammarStartShape slice0) tree.tree with
  | .inl t => Concrete.Elab.surfaceProgram t
  | .inr _ => none

/-- The specification's outcome of an accepted program: the source semantics. -/
def specOutcome (program : ConcreteSpec.Surface0.Program) : String :=
  match ConcreteSpec.Slice0Source.eval program with
  | .ok n => if 0 ≤ n ∧ n < 256 then s!"exit {n}" else s!"value {n} out of range"
  | .error (_, .trap _ _) => "trap"
  | .error (_, .stuck _) => "stuck"

/-- The compiler's outcome of a run's carriers: the Memory evaluation. -/
def memoryOutcome {profile : Profile} (c : Carriers slice0 profile) : String :=
  match Memory.Evaluate.evaluate c.memory 1000000 with
  | .ok (.returned status stderr) => if stderr.isEmpty then s!"exit {status.toNat}" else "exit with stderr"
  | .ok (.trapped ..) => "trap"
  | .ok _ => "other observation"
  | .error _ => "memory evaluation refused"

/-- The front end and the compiler's outcome: the registered chain from the bytes. -/
def native (bytes : BuildBytes) (route : Route) : Verdict :=
  match bytes.load with
  | .error r => .refused r
  | .ok loaded =>
    let passes := production (productionProfile .lcb target (ssaWorkOf loaded.resolution.settings))
    let src := loaded.input.stageSource
    match (carriers passes route src).mapError (Failure.toRefusal .lcb) with
    | .error r => .refused r
    | .ok c =>
      match (registry passes).lexer.run src with
      | .error _ => .noVerdict "the lexer refused an accepted input"
      | .ok stream =>
        match (registry passes).parser.run stream with
        | .error _ => .noVerdict "the parser refused an accepted input"
        | .ok ast =>
          match programOf ast with
          | none => .noVerdict "the decoder refused an accepted tree"
          | some program => .accepted (reprStr program) (memoryOutcome c)

/-- The kernel-evaluable front end: the same chain with the sparse engine's parser run, and the
specification's source semantics on acceptance. -/
def reference (bytes : BuildBytes) (route : Route) : Verdict :=
  match bytes.load with
  | .error r => .refused r
  | .ok loaded =>
    let passes := production (productionProfile .lcb target (ssaWorkOf loaded.resolution.settings))
    let src := loaded.input.stageSource
    match KernelEval.runSparse passes route src with
    | none => .noVerdict "the sparse engine stopped"
    | some (.error failure) => .refused (failure.toRefusal .lcb)
    | some (.ok _) =>
      match Concrete.Lex.lexStream src with
      | .error _ => .noVerdict "the lexer refused an accepted input"
      | .ok stream =>
        match (Parse.KernelEval.runEarlySparse stream.parserView).2 with
        | some (.ok ast) =>
          match programOf ast with
          | none => .noVerdict "the decoder refused an accepted tree"
          | some program => .accepted (reprStr program) (specOutcome program)
        | _ => .noVerdict "the sparse engine refused an accepted input"

/-- The planted acceptance of malformed UTF-8: `C0 xx` and `C1 xx` read as the byte they encode. -/
def plantOverlong (b : Bytes) : Bytes := Id.run do
  let mut out : Bytes := #[]
  let mut i := 0
  while i < b.size do
    let c := b[i]!
    if (c == 0xC0 || c == 0xC1) && i + 1 < b.size && b[i + 1]! &&& 0xC0 == 0x80 then
      out := out.push (((c &&& 0x01) <<< 6) ||| (b[i + 1]! &&& 0x3F))
      i := i + 2
    else
      out := out.push c
      i := i + 1
  return out

def hasOverlongLead (b : Bytes) : Bool :=
  (List.range b.size).any fun i =>
    (b[i]! == 0xC0 || b[i]! == 0xC1) && i + 1 < b.size && b[i + 1]! &&& 0xC0 == 0x80

def hex (b : Bytes) : String :=
  let digits := "0123456789abcdef".toList.toArray
  b.foldl (fun (s : String) (c : UInt8) => (s.push digits[(c >>> 4).toNat]!).push digits[(c &&& 15).toNat]!) ""

/-! ## The campaign -/

structure Case where
  source : Bytes
  manifest : Option Bytes := none
  path : Bytes := utf8 "main.con"
  label : String
  deriving Inhabited

structure Options where
  seed : UInt64 := 20261211
  cases : Nat := 150
  caseMs : Nat := 20000
  concrete : Option String := none
  native : Nat := 64

structure Report where
  cases : Nat := 0
  disagreements : Array (Case × String) := #[]
  classes : Std.HashMap String Nat := {}
  slowestMs : Nat := 0
  slowest : String := ""
  nativeRuns : Nat := 0
  pathCases : Nat := 0

/-- The fixtures every mutator of the fixed prefix applies to: an accepted program, a trapping one
and a refused one. -/
def prefixFixtures : List String :=
  ["tests/slice0/answer.con", "tests/slice0/overflow.con", "tests/slice0/syntax_error.con"]

def validManifest : Bytes := utf8 "language-rules-version = \"0.1\"\n"

/-- Run `f` on a dedicated thread and wait at most `ms` milliseconds for it. -/
def withinMs {α : Type} (ms : Nat) (f : Unit → α) : IO (Option α) := do
  let work := Task.spawn (prio := .dedicated) f
  let timer ← IO.asTask (IO.sleep ms.toUInt32)
  match ← IO.waitAny [work.map some, timer.map fun _ => none] with
  | some value => return some value
  | none => return none

/-- Compare the two sides on both routes. `plant` replaces the native side's source bytes. -/
def judge (plant : Bytes → Bytes) (c : Case) : List (String × Verdict) × Option String :=
  let bytes : BuildBytes := ⟨⟨c.path⟩, c.manifest.map (⟨·⟩), ⟨c.source⟩⟩
  let planted : BuildBytes := { bytes with source := ⟨plant c.source⟩ }
  let results := [Route.checked, .unchecked].map fun route =>
    (route, native planted route, reference bytes route)
  let verdicts := results.map fun (route, _, r) => (reprStr route, r)
  match results.find? (fun (_, n, r) => !(n == r)) with
  | some (route, n, r) =>
    (verdicts, some s!"{reprStr route}: native {n.render}; reference {r.render}")
  | none =>
    match results.find? (fun (_, n, _) => match n with | .noVerdict _ => true | _ => false) with
    | some (route, n, _) => (verdicts, some s!"{reprStr route}: {n.render}")
    | none =>
      -- Accepted on both sides: the compiler's Memory outcome is compared with the spec's.
      let outcome := results.findSome? fun (route, n, r) => match n, r with
        | .accepted _ o, .accepted _ u =>
          if o == u then none else some s!"{reprStr route}: compiler {o}, specification {u}"
        | _, _ => none
      (verdicts, outcome)

/-- The native executable's leg on a refused input: its exit code and exact stderr. -/
def nativeLeg (concrete : String) (c : Case) (refusal : Refusal) : IO (Option String) := do
  IO.FS.withTempDir fun dir => do
    IO.FS.writeBinFile (dir / "main.con") ⟨c.source⟩
    if let some m := c.manifest then IO.FS.writeBinFile (dir / "Concrete.toml") ⟨m⟩
    let out ← IO.Process.output { cmd := concrete, args := #["build", "main.con", "-o", "out"], cwd := dir }
    let expected := refusal.render.push '\n'
    if out.exitCode == refusal.exitCode && out.stderr == expected && out.stdout.isEmpty then
      return none
    return some s!"native executable: exit {out.exitCode}, stderr {repr out.stderr}; expected exit {refusal.exitCode}, stderr {repr expected}"

def pathAlphabet : Array Bytes :=
  #[utf8 "/", utf8 "\\", utf8 ".", utf8 "..", utf8 " ", #[0x00], #[0x1F], #[0x7F], #[0x80], #[0xC3, 0xA9],
    #[0xC0, 0xAF], #[0xFF], utf8 "a", utf8 "A", utf8 ":", utf8 "con", utf8 "CON", utf8 "-", utf8 "_"]

/-- Path admission against the specification's independent byte rules. -/
def judgePath (raw : Bytes) : Option String :=
  let text := SourceText.ofBytes raw.toList
  let admitted := (SourcePath.parse text).toBool
  let valid := decide (SourcePath.Reference.Valid text)
  if admitted == valid then none
  else some s!"path {hex raw}: admission {admitted}, reference rules {valid}"

def runCampaign (o : Options) (plant : Bytes → Bytes) (fixtures : Array (String × Bytes))
    (log : Bool) : IO Report := do
  let mut rng : Rng := ⟨o.seed⟩
  let mut report : Report := {}
  let mut corpus : Array Case := fixtures.map fun (name, b) => { source := b, label := name }
  -- The fixed prefix: every mutator on each prefix fixture, then a manifest of each kind on the
  -- first. The other fixtures enter through the corpus.
  let mut queue : Array Case := #[]
  for (name, b) in fixtures.filter (prefixFixtures.contains ·.1) do
    for m in Mutator.all do
      let (x, r) := m.apply rng b
      rng := r
      queue := queue.push { source := x, label := s!"{name}+{m.name}" }
  if let some (name, b) := fixtures.find? (·.1 == "tests/slice0/answer.con") then
    queue := queue.push { source := b, manifest := some validManifest, label := s!"{name} with manifest" }
    for m in Mutator.all do
      let (x, r) := m.apply rng validManifest
      rng := r
      queue := queue.push { source := b, manifest := some x, label := s!"{name} with manifest+{m.name}" }
  let total := max o.cases queue.size
  let mut index := 0
  while index < total do
    let c ← if h : index < queue.size then pure queue[index] else do
      let (base, r) := rng.pick corpus
      let (k, r) := r.below 3
      let mut x := base.source
      let mut r := r
      let mut names : Array String := #[]
      for _ in [0:k + 1] do
        let (m, r') := r.pick Mutator.all
        let (y, r'') := m.apply r' x
        x := y; r := r''; names := names.push m.name
      rng := r
      pure { base with source := x, label := s!"{base.label}+{"+".intercalate names.toList}" }
    index := index + 1
    if log && index % 25 == 0 then
      IO.eprintln s!"frontend-fuzz progress {index}/{total}"
      (← IO.getStderr).flush
    let start ← IO.monoMsNow
    let some (verdicts, problem) ← withinMs o.caseMs (fun _ => judge plant c)
      | throw (IO.userError s!"case {c.label} exceeded {o.caseMs} ms: source {hex c.source}")
    let elapsed := (← IO.monoMsNow) - start
    report := { report with cases := report.cases + 1 }
    if elapsed > report.slowestMs then report := { report with slowestMs := elapsed, slowest := c.label }
    if let some p := problem then
      report := { report with disagreements := report.disagreements.push (c, p) }
      if log then
        IO.println s!"DISAGREE {c.label}: {p}\n  source {hex c.source}\n  manifest {(c.manifest.map hex).getD "-"}"
    for (_, v) in verdicts do
      let cls := v.cls
      unless report.classes.contains cls do
        corpus := if corpus.size < 512 then corpus.push c else corpus
      report := { report with classes := report.classes.insert cls (report.classes.getD cls 0 + 1) }
    -- The native executable on refused inputs (the checked route is the CLI's).
    if let (some concrete, some (_, .refused refusal)) := (o.concrete, verdicts.head?) then
      if problem.isNone && report.nativeRuns < o.native then
        report := { report with nativeRuns := report.nativeRuns + 1 }
        if let some p ← nativeLeg concrete c refusal then
          report := { report with disagreements := report.disagreements.push (c, p) }
          if log then IO.println s!"DISAGREE {c.label}: {p}\n  source {hex c.source}"
  -- Paths: mutations of production paths.
  let paths := #[utf8 "main.con", utf8 "tests/slice0/answer.con", utf8 "src/a.con"]
  for i in [0:o.cases] do
    let (base, r) := rng.pick paths
    let (piece, r) := r.pick pathAlphabet
    let (x, r) := insertRandom r base piece
    let (k, r) := r.below 4
    let x := if k == 0 then x.extract 0 (i % (x.size + 1)) else x
    rng := r
    report := { report with pathCases := report.pathCases + 1 }
    if let some p := judgePath x then
      report := { report with disagreements := report.disagreements.push ({ source := #[], path := x, label := "path" }, p) }
      if log then IO.println s!"DISAGREE path: {p}"
  return report

def parseArgs : List String → Options → Except String Options
  | [], o => .ok o
  | "--seed" :: v :: rest, o => match v.toNat? with
    | some n => parseArgs rest { o with seed := n.toUInt64 }
    | none => .error s!"bad seed {v}"
  | "--cases" :: v :: rest, o => match v.toNat? with
    | some n => parseArgs rest { o with cases := n }
    | none => .error s!"bad case count {v}"
  | "--case-ms" :: v :: rest, o => match v.toNat? with
    | some n => parseArgs rest { o with caseMs := n }
    | none => .error s!"bad case limit {v}"
  | "--native" :: v :: rest, o => match v.toNat? with
    | some n => parseArgs rest { o with native := n }
    | none => .error s!"bad native count {v}"
  | "--concrete" :: v :: rest, o => parseArgs rest { o with concrete := some v }
  | a :: _, _ => .error s!"unknown argument {a}"

def main (args : List String) : IO UInt32 := Concrete.CheckAnswer.check do
  let o ← match parseArgs args {} with
    | .ok o => pure o
    | .error e => Concrete.CheckAnswer.fail e
  let dir : System.FilePath := "tests/slice0"
  let entries ← (← dir.readDir).filterM fun e => pure (e.path.extension == some "con")
  let names := (entries.map (·.fileName)).qsort (· < ·)
  let fixtures ← names.mapM fun (n : String) => do
    return (s!"tests/slice0/{n}", (← IO.FS.readBinFile (dir / n)).data)
  Concrete.CheckAnswer.require (!fixtures.isEmpty) "no production fixtures under tests/slice0"
  let report ← runCampaign o id fixtures true
  let classes := (report.classes.toList.map fun (k, n) => s!"{k}={n}").toArray.qsort (· < ·)
  IO.println s!"frontend-fuzz seed {o.seed}: {report.cases} source cases from {fixtures.size} fixtures, {report.pathCases} path cases, {report.nativeRuns} native-executable runs, slowest {report.slowestMs} ms ({report.slowest})"
  IO.println s!"frontend-fuzz outcome classes ({classes.size}): {", ".intercalate classes.toList}"
  Concrete.CheckAnswer.require report.disagreements.isEmpty
    s!"{report.disagreements.size} disagreements (findings for ISSUES.tsv)"
  -- The planted acceptance of malformed UTF-8 must be caught, and only on overlong inputs.
  let planted ← runCampaign { o with concrete := none, cases := 0 } plantOverlong fixtures false
  Concrete.CheckAnswer.require (!planted.disagreements.isEmpty)
    "the planted acceptance of overlong UTF-8 was not caught"
  Concrete.CheckAnswer.require (planted.disagreements.all fun (c, _) => hasOverlongLead c.source)
    "the planted control disagreed on an input without an overlong sequence"
  IO.println s!"frontend-fuzz planted overlong acceptance caught on {planted.disagreements.size} inputs"

end FrontendFuzz

def main (args : List String) : IO UInt32 := FrontendFuzz.main args
