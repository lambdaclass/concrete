import Concrete.Driver.Build
import Concrete.Memory.Evaluate
import Concrete.CheckAnswer
import Concrete.SourceExecution
import ConcreteChecks.IndependentSpec.Compare
import ConcreteChecks.Exhaustive.Harness
import ConcreteChecks.StageInterfaces.Slice0Bytes

/-!
# Slice 0 front-end fuzzing (R-0760)

A seeded, bounded campaign over the bytes one `concrete build` reads (`Driver.BuildBytes`): the
`SOURCE` argument, `Concrete.toml` or its absence, and the source file. It is a test, not a proof:
it qualifies the linked `concrete` front end and finds bugs.

**Inputs.** A Lean-only generator (splitmix64 from the seed) produces source files, manifests and
paths. Every campaign starts with a fixed prefix: each mutator applied once to three production
fixtures of `tests/slice0` (`prefixFixtures`; the other fixtures seed the corpus), each mutator
applied once to a valid manifest, and the size cases (below), so every category runs whatever the
seed. The seeded tail picks an input from the corpus, applies one to three mutators, and adds the
result to the corpus when it reaches a feature no earlier input reached. Two kinds count. The
linked executable's own reports (with `--concrete`): on a refusal, its exit status, its
diagnostic's code, the rule it cites and where it points, read from its stderr, with a source
location classified by the kind of the token that starts at the byte it names
(`nativeRefusalFeature`); on an acceptance, how each image ended and the first word of its stderr
(`nativeImageFeature`). And the front end's decisions as the Lean code makes them (`features`): a
pair of adjacent token kinds of the lexed stream, a refusal's rule with the kind of the token at
its location, the stage that refused a load, an acceptance on a route, or the independent
reference's verdict class. The run reports how many corpus additions a new linked-executable
feature decided alone (no front-end feature of the case was new). The linked executable's instruction coverage is not observable: that needs
compile-time instrumentation of its C (the Lean compiler's output) and a runtime that writes the
counters, which this Lean-only campaign cannot add; its observable reports are the strongest
feedback it has from the executable. Mutators: whitespace (space, tab, LF, CR, CRLF, VT, FF), line
and block comments (including unterminated), LF→CRLF, a byte-order mark (leading and inside), NUL,
valid two-, three- and four-byte UTF-8, overlong encodings, surrogates, truncated sequences (inside
and at the end), invalid and unexpected continuation bytes, code points above U+10FFFF and the
bytes F5–FF, digit runs (up to and past the scanner's 1,024-digit limit), truncation, byte flips,
deletions and duplications, parenthesis nesting, long inputs (`//` and TOML `#` comments past the
manifest's 64 KiB envelope) and uniform random bytes. Manifests are mutated from a valid one with
the same mutators; paths are mutated from production paths with path-specific bytes.

**Size cases.** Always run, Lean legs and linked executable both: parenthesis nesting at depths 8,
512, 65,536 and 200,000, a one-MiB comment, and one MiB of empty string literals before a character
no token starts with (refused under `Lexed@2` at that last byte). Before ISS-0200 the scanner
measured the rest of the file at every literal; by its measured times (10 s for one scan of
160 KB, four times as long for twice the bytes) this case needed about seven minutes, past the default
`--case-ms`. Each has an outcome computed from its construction
alone (`Pinned`, `sizeCases`), which both Lean legs must give: the valid form exits 1 (nesting) or
42 (comment). The refused form has a dropped closing parenthesis (refused under `Parsed@1` at the
`;` after the last `)`, byte 25 + 2·depth) or a trailing `;` after the comment's program (refused
under `Parsed@1` at that `;`, the last byte). So the parser, not an earlier stage, decides it, after
reading the input up to that byte. The linked executable must give the CLI's verdict exactly
(`cliRefusal`): the nesting depths past `Driver.nestingLimit` are refused before the parser runs
(`Driver.sourceLimitRefusal`, `WithinLimit@1`). A depth of 1,000,000 runs on the executable alone
(`runDeepNesting`), against the CLI's source-limit refusal computed in Lean. The Lean legs run the unchecked route, which the executable does
not, on source files of at most 1,024 bytes (`uncheckedBytes`): past the front end, that route's
lowering takes time superlinear in the number of additions, which the SSA work limit does not
bound, a finding recorded each run (`runKnownSSA`).

**Comparisons, per input.**

1. Kernel-evaluable front end, both routes (the unchecked one on files of at most 1,024 bytes):
   the registered chain from the bytes (`Driver.carriers`) and the same chain with the parser run
   taken from the certified sparse engine (`Driver.KernelEval.runSparse`, the function kernel
   controls evaluate) give the same `Refusal` value (rule ID, location and detail), or both accept
   and decode the same surface program; on acceptance the compiler's Memory evaluation of the
   run's carrier and the specification's source semantics (`Slice0Source.observe`) give the same
   observation (status and exact stderr bytes, so a trap's kind, line, column and site).
2. Independent byte-to-verdict reference, both routes, on source files of at most 16 KiB
   (`independentBytes`) with the CLI's path and no manifest:
   `ConcreteChecks.IndependentSpec.Slice0.run` against the existing side (`Compare.existing`), by
   rule, primary offset and trap site (`Compare.verdict`). A disagreement is allowed only when
   `Compare.explain` explains it by the recorded findings F1–F6, or when it is the recorded
   over-limit class (`overLimit`: the existing lexer stops at its 1,024-digit limit with
   `WithinLimit@1` exactly at the digit the independent lexical reading predicts, the first digit
   past the limit; the independent semantics has no limit). The run counts each class. A fixed
   control (`overLimitControl`) pins that location: a refusal one byte later is not the class.
3. Paths: path admission (`SourcePath.parse`) accepts exactly the paths the specification's
   independent byte rules accept (`SourcePath.Reference.Valid`).
4. With `--concrete PATH`, the linked executable, in a fresh directory, on every input the CLI
   refuses and every refused path, and on accepted inputs within a quota per category (`--native-accepted`,
   default 4, for each of the fixed prefix's sources, its manifests and the seeded tail; so no
   category is starved by an earlier one) plus every size case. The CLI's verdict is the checked
   route's, except for the refusals `concrete build` adds to the registered chain (`cliRefusal`:
   the source limits before the source phase, the stack policy after an acceptance). On a
   refused input `PATH build main.con -o out` exits with the refusal's exit code, writes exactly
   its diagnostic rendered against the files read (`Refusal.renderIn`, as the CLI renders it;
   without a source when loading refused) on stderr and nothing on stdout, and writes no output; on an
   accepted input it exits 0 and both images (`out/lcb.exe`, `out/llvm.exe`) end with the
   specification's observation: the exit status, or the trap status and the exact trap line. A
   refused path is passed as the `SOURCE` argument itself.
5. Time: each input, the Lean legs and every process of the native leg together, finishes within
   `--case-ms` milliseconds; a hang or a resource blowup fails the check (an answer, not a tool
   failure) and prints the input. Processes run in their own session and are killed with their
   group at the deadline; a process the deadline has passed is not started. Where
   `/proc/thread-self` exists (Linux), they run under the exhaustive harness's runner
   (`Exhaustive.Harness.runProcess`), which reads a process's wait status from `/proc` and so
   tells a death by signal from an exit; elsewhere (macOS) under the portable runner
   (`runPortable`: `setsid`, `tryWait` polling, a group kill at the deadline), where Lean reports
   a death by signal `s` as the status `128 + s` and gives no other access to the raw wait
   status. On that runner an image ending with a status of 128 or more is never counted as
   matching the expected status: if it would match, it is counted as unverified (an exit or a
   death by signal; the Linux shard, which runs the same campaign, verifies it). The runner
   controls (`runnerControls`) check, on every platform, that the portable runner stops `sleep 30`
   at a 300 ms deadline, that a death by `SIGABRT` is left unverified against an expected exit 134,
   and that stopping the group of an already reaped child is not an error; and, on Linux, that the
   harness runner reports that death as signal 6 and that both runners give the same ending and
   output on a refused build. `--portable` runs the native leg under the portable runner on any
   platform, so the macOS path runs on Linux too.

**Planted control.** Three fixed, otherwise valid inputs hold an overlong two-, three- and
four-byte encoding of `/` inside a line comment. On each the registered chain must refuse with
`Lexed@2` at the first byte no well-formed sequence has there (`plantedInputs`), and the same
comparison (`judge`) with the compiled side reading the source through `plantOverlong`, which
decodes every overlong form as the scalar it encodes, must report a disagreement in which the
planted side accepts with exit 42.

**Records.** The run prints its runner, seed, case counts, corpus size and the additions a
linked-executable feature decided alone, the feature counts and the linked executable's features,
outcome classes, the independent reference's classes, the native-leg counts per category, the
size cases with their outcomes by construction, the deep-nesting case, the known SSA-work case and
the slowest case.
A disagreement prints the input's bytes in hex and both verdicts: a finding to file in
`ISSUES.tsv`.

The campaign is compiled, in its own workspace beside the repository (`frontend_fuzz.toml`, as
`tests.sh` lays it out): Lean's interpreter stops at its recursion limit below the nesting depths
the size cases run, which the compiled front end, like the linked executable, reads. From the
repository root inside `nix develop`, after `lake build concrete`, with `$dir` a fresh directory:

```
ln -s "$PWD" "$dir/workspace"; cp scripts/checks/compiler/frontend_fuzz.lean "$dir/Main.lean"
cp scripts/checks/compiler/frontend_fuzz.toml "$dir/lakefile.toml"; cp lean-toolchain "$dir/"
lake -d "$dir" build
"$dir/.lake/build/bin/frontend-fuzz" [--seed S] [--cases N] [--case-ms MS] [--concrete PATH] \
  [--native-accepted N] [--portable]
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
  (xs[i]?.getD default, r)

abbrev Bytes := Array UInt8

def utf8 (s : String) : Bytes := s.toUTF8.data

def insertAt (b : Bytes) (i : Nat) (x : Bytes) : Bytes :=
  b.extract 0 i ++ x ++ b.extract i b.size

def repeated (n : Nat) (x : Bytes) : Bytes := (List.replicate n x).foldl (· ++ ·) #[]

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

def Mutator.name (m : Mutator) : String := ((reprStr m).splitOn ".").getLast?.getD ""

/-- Insert `x` at a random offset of `b`. -/
def insertRandom (r : Rng) (b : Bytes) (x : Bytes) : Bytes × Rng :=
  let (i, r) := r.below (b.size + 1)
  (insertAt b i x, r)

/-- `return` of `1` inside `depth` parentheses; `close` of them closed. -/
def nested (depth close : Nat) : Bytes :=
  utf8 "fn main() -> u8 { return " ++ repeated depth (utf8 "(") ++ utf8 "1" ++
    repeated close (utf8 ")") ++ utf8 "; }\n"

/-- The longest input a mutator writes: past the manifest's 64 KiB envelope. -/
def longSizes : Array Nat := #[1024, 16384, 70000]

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
    insertRandom r b (repeated n d)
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
    let (c, r) := r.pick #[d, d - 1, d + 1]
    (nested d c, r)
  | .long =>
    let (n, r) := r.pick longSizes
    let (lead, r) := r.pick #[utf8 "// ", utf8 "# "]
    (b ++ lead ++ repeated n #[0x61] ++ utf8 "\n", r)
  | .random =>
    let (n, r) := r.below 65
    (List.range n).foldl (fun (acc, r) _ => let (x, r) := r.below 256; (acc.push x.toUInt8, r)) (#[], r)

/-! ## Verdicts -/

abbrev target : Backend.LCB.Target := .x86_64Linux

/-- The largest source file the Lean legs run on the unchecked route, which the linked executable
does not run. Past the front end, that route's lowering takes time superlinear in the number of
additions, unmetered by the SSA work limit: `return 42 + 0 + … + 0` takes 1.9 s at 120 additions,
18 s at 240 and 356 s at 481 (compiled; 0.5 s at 481 on the checked route), and 23 s at 240 with the
limit lowered to 4,000,000 ticks, so the time is spent before the meter stops it (a finding,
`runKnownSSA`). Larger files run the checked route only, counted. -/
def uncheckedBytes : Nat := 1024

/-- An observation of a run, by status and exact stderr bytes (a trap line names its kind, line,
column and site). -/
def observationKey : ConcreteSpec.Transition.Observation → String
  | .returned status stderr => s!"exit {status.toNat} stderr {repr (Exhaustive.text stderr)}"
  | .trapped status _ _ stderr => s!"trap {status.toNat} stderr {repr (Exhaustive.text stderr)}"
  | .startupRefused status stderr => s!"startup {status.toNat} stderr {repr (Exhaustive.text stderr)}"
  | .resourceExhausted => "resource exhausted"

/-- What one side does with an input on a route. An acceptance carries the decoded program and
its observation (`observationKey`) and, for the specification's side, the exact native
expectation. -/
inductive Verdict where
  | refused (refusal : Refusal)
  | accepted (program : String) (observation : String)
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

def programOf (tree : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)) :
    Option ConcreteSpec.Surface0.Program :=
  match cast (sliceGrammarStartShape slice0) tree.tree with
  | .inl t => Concrete.Elab.surfaceProgram t
  | .inr _ => none

/-- The specification's observation of an accepted program on the project it was loaded as. -/
def specObservation (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (program : ConcreteSpec.Surface0.Program) : Option ConcreteSpec.Transition.Observation :=
  ConcreteSpec.Slice0Source.observe (project, program)
    (.done (ConcreteSpec.Slice0Source.eval program))

/-- The compiler's observation of a run's carriers: the Memory evaluation. -/
def memoryObservation {profile : Profile} (c : Carriers slice0 profile) : String :=
  match Memory.Evaluate.evaluate c.memory 1000000 with
  | .ok o => observationKey o
  | .error _ => "memory evaluation refused"

/-- The kind of the token that starts at byte `offset` of the source file; `eof` past the last
token, `-` when none starts there. -/
def kindAtOffset (view : ParserView) (offset : Nat) : String :=
  match view.tokens.find? (·.span.startOffset == offset) with
  | some t => reprStr t.value.kind
  | none => if offset ≥ (view.tokens.back?.map (·.span.endOffset)).getD 0 then "eof" else "-"

/-- The kind of the token a refusal's location starts at, `-` when none does. -/
def kindAt (view : ParserView) (refusal : Refusal) : String :=
  match refusal.reference with
  | some (_, .file span) => kindAtOffset view span.startOffset
  | _ => "-"

def ruleOf (refusal : Refusal) : String :=
  match refusal.reference with
  | some (rule, _) => s!"{rule.val.name}@{rule.val.rev}"
  | none => refusal.code

/-- The front-end features an input reaches on a route (the corpus guidance): the pairs of
adjacent token kinds, and the outcome with the refusal's rule and the kind at its location. -/
def features (route : Route) (view : Option ParserView) (verdict : Verdict) : Array String :=
  let kinds := (view.map fun v => v.tokens.map fun t => reprStr t.value.kind).getD #[]
  let pairs := (List.range (kinds.size - 1)).toArray.map fun i =>
    s!"tokens {kinds[i]?.getD ""} {kinds[i + 1]?.getD ""}"
  let outcome := match verdict, view with
    | .refused r, some v => s!"{reprStr route} refused {ruleOf r} at {kindAt v r}"
    | .refused r, none => s!"{reprStr route} refused before parsing {ruleOf r}"
    | .accepted .., _ => s!"{reprStr route} accepted"
    | .noVerdict why, _ => s!"{reprStr route} no verdict {why}"
  pairs.push outcome

/-- The registered chain from the bytes: what `concrete build` computes, with its features and
the lexed stream's view (`none` when it does not lex). -/
def compiled (bytes : BuildBytes) (route : Route) : Verdict × Array String × Option ParserView :=
  match bytes.load with
  | .error r => let v := .refused r; (v, features route none v, none)
  | .ok loaded =>
    let passes := production (productionProfile .lcb target (ssaWorkOf loaded.resolution.settings) (imageStackBytesOf loaded.resolution.settings))
    let src := loaded.input.stageSource
    let lexed := (registry passes).lexer.run src
    let view := lexed.toOption.map (·.parserView)
    let verdict := match (carriers passes route src).mapError (Failure.toRefusal .lcb), lexed with
      | .error r, _ => .refused r
      | .ok _, .error _ => .noVerdict "the lexer refused an accepted input"
      | .ok c, .ok stream =>
        match (registry passes).parser.run stream with
        | .error _ => .noVerdict "the parser refused an accepted input"
        | .ok ast =>
          match programOf ast with
          | none => .noVerdict "the decoder refused an accepted tree"
          | some program => .accepted (reprStr program) (memoryObservation c)
    (verdict, features route view verdict, view)

/-- What `concrete build` (`Driver.selectBuild`) refuses beyond the registered chain's verdict
`chain` on the bytes: a loaded source past the token or nesting limit (`sourceLimitRefusal`,
before the source phase), and, after an acceptance, a manifest that sets
`[policy] max-stack-bytes` on a target without a final-image checker (`targetStackRefusal`). -/
def cliRefusal (bytes : BuildBytes) (chain : Verdict) : Option Refusal :=
  match bytes.load, chain with
  | .error _, _ => none
  | .ok loaded, .accepted .. =>
    sourceLimitRefusal loaded.input.stageSource <|> targetStackRefusal loaded.manifest target .lcb
  | .ok loaded, _ => sourceLimitRefusal loaded.input.stageSource

/-- The source the CLI renders a refusal against: the loaded stage source, `none` when loading
refused (`Driver.selectBuild`'s `onLoad`). -/
def readSource (bytes : BuildBytes) : Option Source :=
  bytes.load.toOption.map (·.input.stageSource)

/-- The kernel-evaluable front end: the same chain with the sparse engine's parser run, and the
specification's source semantics on acceptance, with the exact native expectation. -/
def reference (bytes : BuildBytes) (route : Route) : Verdict × Option Exhaustive.Expected :=
  match bytes.load with
  | .error r => (.refused r, none)
  | .ok loaded =>
    let passes := production (productionProfile .lcb target (ssaWorkOf loaded.resolution.settings) (imageStackBytesOf loaded.resolution.settings))
    let src := loaded.input.stageSource
    match KernelEval.runSparse passes route src with
    | none => (.noVerdict "the sparse engine stopped", none)
    | some (.error failure) => (.refused (failure.toRefusal .lcb), none)
    | some (.ok _) =>
      match Concrete.Lex.lexStream src with
      | .error _ => (.noVerdict "the lexer refused an accepted input", none)
      | .ok stream =>
        match (Parse.KernelEval.runEarlySparse stream.parserView).2 with
        | some (.ok ast) =>
          match programOf ast with
          | none => (.noVerdict "the decoder refused an accepted tree", none)
          | some program =>
            match specObservation src.project program with
            | some o@(.returned status stderr) =>
              (.accepted (reprStr program) (observationKey o),
                if stderr.isEmpty then some (.exit status.toNat) else none)
            | some o@(.trapped status _ _ stderr) =>
              (.accepted (reprStr program) (observationKey o), some (.trap status.toNat stderr))
            | some o => (.accepted (reprStr program) (observationKey o), none)
            | none => (.noVerdict "the source semantics gives no observation", none)
        | _ => (.noVerdict "the sparse engine refused an accepted input", none)

/-- The over-limit class: the independent lexical reading stops at the digit limit at offset `q`
(the first digit past the limit of the first integer that passes it, `Compare.integerStop`), and
the existing side refuses with `WithinLimit@1` at exactly `q`. -/
def overLimit (bytes : List UInt8) (theirs : ConcreteChecks.IndependentSpec.Compare.Existing) : Bool :=
  match ConcreteChecks.IndependentSpec.Compare.lexicalReading bytes, theirs with
  | .limit q, .refused ⟨``ConcreteSpec.Core.Slice0Rules.WithinLimit, 1⟩ q' none => q == q'
  | _, _ => false

/-- The independent reference's class of a source file on a route: `same`, a finding set
`Compare.explain` gives, or the over-limit class (`overLimit`); `none` for an unexplained
disagreement. -/
def independentClass (bytes : List UInt8) (route : ConcreteChecks.IndependentSpec.Slice0.Route) :
    Option String :=
  open ConcreteChecks.IndependentSpec in
  let mine := Slice0.run route bytes
  let theirs := Compare.existing route bytes
  match Compare.verdict mine theirs with
  | .same => some "same"
  | _ =>
    match Compare.explain bytes route theirs with
    | e :: _ => some s!"explained {reprStr e}"
    | [] =>
      if overLimit bytes theirs then some "over the digit limit (WithinLimit@1 at the predicted digit)"
      else none

/-- Each overlong form (two-, three- and four-byte) read as the scalar it encodes: the planted
acceptance of malformed UTF-8. -/
def plantOverlong (b : Bytes) : Bytes := Id.run do
  let cont (i : Nat) := i < b.size && (b[i]?.getD 0) &&& 0xC0 == 0x80
  let low (i : Nat) := ((b[i]?.getD 0) &&& 0x3F).toNat
  let mut out : Bytes := #[]
  let mut i := 0
  while i < b.size do
    let c := b[i]?.getD 0
    if (c == 0xC0 || c == 0xC1) && cont (i + 1) then
      out := out.push ((c.toNat &&& 0x01) * 64 + low (i + 1)).toUInt8
      i := i + 2
    else if c == 0xE0 && cont (i + 1) && (b[i + 1]?.getD 0) < 0xA0 && cont (i + 2) then
      out := out.push ((low (i + 1) &&& 0x01) * 64 + low (i + 2)).toUInt8
      i := i + 3
    else if c == 0xF0 && cont (i + 1) && (b[i + 1]?.getD 0) < 0x90 && cont (i + 2) && cont (i + 3) then
      out := out.push ((low (i + 2) &&& 0x01) * 64 + low (i + 3)).toUInt8
      i := i + 4
    else
      out := out.push c
      i := i + 1
  return out

def hex (b : Bytes) : String :=
  let digits := "0123456789abcdef".toList.toArray
  b.foldl (fun (s : String) (c : UInt8) =>
    (s.push (digits[(c >>> 4).toNat]?.getD '0')).push (digits[(c &&& 15).toNat]?.getD '0')) ""

/-! ## The campaign -/

/-- An expected outcome computed from a case's construction, independently of every front end the
campaign compares: an acceptance whose program exits with `status` and writes nothing on stderr,
or a refusal citing `rule` at byte `offset` of the source file. -/
inductive Pinned where
  | exits (status : Nat)
  | refused (rule : ConcreteSpec.Core.RuleId) (offset : Nat)

def Pinned.render : Pinned → String
  | .exits n => s!"exit {n}"
  | .refused rule offset => s!"{rule.name}@{rule.rev} at byte {offset}"

/-- Whether a verdict is the pinned outcome; `none` when it is, else the difference. -/
def Pinned.check (p : Pinned) (v : Verdict) : Option String :=
  let ok := match p, v with
    | .exits n, .accepted _ o => o == s!"exit {n} stderr {repr (Exhaustive.text ByteArray.empty)}"
    | .refused rule offset, .refused r =>
      match r.reference with
      | some (cited, .file span) => cited.val == rule && span.startOffset == offset
      | _ => false
    | _, _ => false
  if ok then none else some s!"expected {p.render} by construction, got {v.render}"

/-- Where a case comes from, for the per-category quota of linked acceptances: the mutated
fixtures of the fixed prefix (`source`), its mutated manifests (`manifest`), the size cases
(`size`, always run) and the seeded tail (`tail`). -/
inductive Category where
  | source | manifest | size | tail
  deriving BEq, Repr, Inhabited

def Category.name (c : Category) : String := ((reprStr c).splitOn ".").getLast?.getD ""

structure Case where
  source : Bytes
  manifest : Option Bytes := none
  path : Bytes := utf8 "main.con"
  label : String
  category : Category := .tail
  /-- The outcome by construction (size cases). -/
  pinned : Option Pinned := none
  deriving Inhabited

def Case.bytes (c : Case) (plant : Bytes → Bytes := id) : BuildBytes :=
  ⟨⟨c.path⟩, c.manifest.map (⟨·⟩), ⟨plant c.source⟩⟩

structure Options where
  seed : UInt64 := 20261211
  cases : Nat := 150
  caseMs : Nat := 120000
  concrete : Option String := none
  /-- Linked acceptances per category (`Category`); every refusal runs. -/
  nativeAccepted : Nat := 4
  /-- Run the native leg under the portable runner even where the harness runner runs (`--portable`),
  so a Linux machine runs the macOS path. -/
  portable : Bool := false

structure Report where
  cases : Nat := 0
  disagreements : Array (String × String) := #[]
  features : Std.HashSet String := {}
  /-- What the linked executable reported (`nativeRefusalFeature`, `nativeImageFeature`). -/
  nativeFeatures : Std.HashSet String := {}
  /-- Corpus additions a new linked-executable feature decided alone: no front-end feature of the
  case was new. -/
  nativeGrown : Nat := 0
  classes : Std.HashMap String Nat := {}
  independent : Std.HashMap String Nat := {}
  native : Std.HashMap String Nat := {}
  sizes : Array String := #[]
  known : Array String := #[]
  slowestMs : Nat := 0
  slowest : String := ""
  pathCases : Nat := 0
  corpus : Nat := 0

def Report.count (m : Std.HashMap String Nat) (k : String) : Std.HashMap String Nat :=
  m.insert k (m.getD k 0 + 1)

def Report.disagree (r : Report) (label problem : String) : Report :=
  { r with disagreements := r.disagreements.push (label, problem) }

/-- The fixtures every mutator of the fixed prefix applies to: an accepted program, a trapping one
and a refused one. -/
def prefixFixtures : List String :=
  ["tests/slice0/answer.con", "tests/slice0/overflow.con", "tests/slice0/syntax_error.con"]

def validManifest : Bytes := utf8 "language-rules-version = \"0.1\"\n"

/-- The parser's refusal rule. -/
def parsedRule : ConcreteSpec.Core.RuleId := ⟨``ConcreteSpec.Core.Slice0Rules.Parsed, 1⟩

/-- The scanner's refusal rule. -/
def lexedRule : ConcreteSpec.Core.RuleId := ⟨``ConcreteSpec.Core.Slice0Rules.Lexed, 2⟩

/-- The size cases (module docs), each with its outcome by construction: `nested d d` returns 1;
`nested d (d - 1)` lacks its last `)`, so the parser refuses the `;` after the last `)` it has, at
byte `|fn main() -> u8 { return | + d + 1 + (d - 1)`; the commented answer returns 42; with one
more `;` after its last line the parser refuses that `;`, the last byte; after 524,288 empty strings
the scanner refuses the `@`, the last byte. -/
def sizeCases : Array Case :=
  let answer := utf8 "fn main() -> u8 { return 20 + 22; }\n"
  let comment := utf8 "// " ++ repeated 1048576 #[0x61] ++ utf8 "\n"
  let head := (utf8 "fn main() -> u8 { return ").size
  #[8, 512, 65536, 200000].foldl (fun acc d =>
      acc.push { source := nested d d, label := s!"nesting {d}", category := .size,
                 pinned := some (.exits 1) }
        |>.push { source := nested d (d - 1), label := s!"nesting {d}, one parenthesis open",
                  category := .size, pinned := some (.refused parsedRule (head + d + 1 + (d - 1))) })
    #[] ++
  #[{ source := comment ++ answer, label := "one-MiB comment", category := .size,
      pinned := some (.exits 42) },
    { source := comment ++ answer ++ utf8 ";", label := "one-MiB comment, trailing ;",
      category := .size, pinned := some (.refused parsedRule (comment ++ answer).size) },
    { source := repeated 524288 (utf8 "\"\"") ++ utf8 "@", label := "one MiB of empty strings",
      category := .size, pinned := some (.refused lexedRule 1048576) }]

/-- A nesting depth whose parse the linked parser's stack does not reach (audit B6); the CLI refuses
it at the nesting limit before the parser runs (`runDeepNesting`). -/
def deepNesting : Nat := 1000000

/-- Wait at most until `deadline` (monotonic ms) for `f` on a dedicated thread; polling, so no
timer outlives the call. A computation past its deadline keeps its thread: the campaign stops. -/
def withinDeadline {α : Type} (deadline : Nat) (f : Unit → α) : IO (Option α) := do
  let work := Task.spawn (prio := .dedicated) f
  repeat
    if ← IO.hasFinished work then return some work.get
    if (← IO.monoMsNow) ≥ deadline then return none
    IO.sleep 5
  return none

/-- Compare both sides on both routes. `plant` replaces the compiled side's source bytes. Returns
the reference's verdicts, the features, the first problem and the checked route's token view. -/
def judge (plant : Bytes → Bytes) (c : Case) :
    List (Route × Verdict × Option Exhaustive.Expected) × Array String × Option String ×
      Option ParserView :=
  let routes := if c.source.size ≤ uncheckedBytes then [Route.checked, .unchecked] else [.checked]
  let results := routes.map fun route =>
    let (mine, features, view) := compiled (c.bytes plant) route
    let (theirs, expected) := reference c.bytes route
    (route, mine, features, view, theirs, expected)
  let verdicts := results.map fun (route, _, _, _, theirs, expected) => (route, theirs, expected)
  let features := results.foldl (fun acc (_, _, f, _, _, _) => acc ++ f) #[]
  let problem := results.findSome? fun (route, mine, _, _, theirs, _) =>
    if !(mine == theirs) then some s!"{reprStr route}: compiled {mine.render}; kernel-evaluable {theirs.render}"
    else match mine with
      | .noVerdict _ => some s!"{reprStr route}: {mine.render}"
      | _ => none
  let pinned := c.pinned.bind fun p => results.findSome? fun (route, mine, _, _, theirs, _) =>
    (p.check mine).map (s!"{reprStr route}: compiled: " ++ ·) <|>
      (p.check theirs).map (s!"{reprStr route}: kernel-evaluable: " ++ ·)
  (verdicts, features, problem <|> pinned, results.head?.bind fun (_, _, _, view, _, _) => view)

/-- The largest source file the independent reference runs on: a list-based model written for
clarity, it takes more than twenty minutes at nesting depth 65,536, so the size cases are
compared with their outcomes by construction (`Pinned`), the kernel-evaluable front end and the
linked executable only. -/
def independentBytes : Nat := 16384

/-- The independent reference on a source file (CLI path, no manifest), on both routes. -/
def judgeIndependent (c : Case) : List (String × Option String) :=
  [(ConcreteChecks.IndependentSpec.Slice0.Route.checked, "checked"), (.unchecked, "unchecked")].map
    fun (route, name) => (name, independentClass c.source.toList route)

/-! ## Processes -/

/-- How the native leg runs a process. Where `/proc/thread-self` exists (Linux), the exhaustive
harness's runner (`Exhaustive.Harness.runProcess`), which reads how a process ended from `/proc`
and so tells a death by signal `s` from `exit (128 + s)`. Elsewhere (macOS, which has no `/proc`),
the portable runner (`runPortable`). -/
inductive Runner where
  | harness (spawner : Exhaustive.Harness.Spawner)
  | portable

/-- `child.kill`: `SIGKILL` to a `setsid` child's group. A group whose processes have all ended
and been reaped no longer exists (`ESRCH`, error code 3 on Linux and macOS), which leaves nothing
to stop; any other failure is raised. -/
def killGroupOf {cfg : IO.Process.StdioConfig} (child : IO.Process.Child cfg) : IO Unit :=
  try child.kill
  catch
    | .noSuchThing _ 3 _ => pure ()
    | e => throw e

/-- The portable runner: `IO.Process.spawn` in its own session (`setsid`), both pipes read on
dedicated threads, `tryWait` polled until `deadline` (monotonic ms). At the deadline its group is
killed (`killGroupOf`) and it is reaped (`.timedOut`). After it ends, the pipes are drained until
the deadline, or for 1000 ms when it was killed or ended at or after the deadline; if a process it
left behind still holds them, its group is killed (a group already gone is not an error) and the
run counts as timed out (`heldOpen`). Lean reports a death by signal `s` as the status `128 + s`,
the same as `exit (128 + s)`, and Lean 4.35 gives no other access to the raw wait status (the
runtime's `Child.wait` and `tryWait` return the folded status, and macOS has no `/proc`), so the
ending is `.exited` with the status Lean reports, and a status of 128 or more is not verified as
an exit (`Runner.unverified`). -/
def runPortable (cmd : String) (args : Array String) (cwd : System.FilePath) (deadline : Nat) :
    IO Exhaustive.Harness.Run := do
  let child ← IO.Process.spawn
    { cmd, args, cwd, stdin := .null, stdout := .piped, stderr := .piped, setsid := true }
  let out ← IO.asTask child.stdout.readBinToEnd .dedicated
  let err ← IO.asTask child.stderr.readBinToEnd .dedicated
  let mut status := none
  repeat
    status ← child.tryWait
    if status.isSome || (← IO.monoMsNow) > deadline then break
    IO.sleep 2
  let ending : Exhaustive.Harness.Ending ← match status with
    | some s => pure (.exited s.toNat)
    | none =>
      killGroupOf child
      discard child.wait
      pure .timedOut
  let drained := fun _ : Unit => do return (← IO.hasFinished out) && (← IO.hasFinished err)
  let ended ← IO.monoMsNow
  let drainBy := if ending == .timedOut || ended ≥ deadline then ended + 1000 else deadline
  while !(← drained ()) && (← IO.monoMsNow) ≤ drainBy do IO.sleep 2
  unless ← drained () do
    killGroupOf child
    let grace := (← IO.monoMsNow) + 1000
    while !(← drained ()) && (← IO.monoMsNow) ≤ grace do IO.sleep 2
    unless ← drained () do return ⟨.timedOut, .empty, .empty, true, none⟩
    return ⟨.timedOut, ← IO.ofExcept out.get, ← IO.ofExcept err.get, true, none⟩
  return ⟨ending, ← IO.ofExcept out.get, ← IO.ofExcept err.get, false, none⟩

/-- Run `cmd` (an absolute path, or a name on `PATH`) in `cwd` until `deadline`; a call made at or
after the deadline does not start the process and is timed out. -/
def Runner.run (r : Runner) (cmd : String) (args : Array String) (cwd : System.FilePath)
    (deadline : Nat) : IO Exhaustive.Harness.Run := do
  let now ← IO.monoMsNow
  if now ≥ deadline then return { ending := .timedOut, stdout := .empty, stderr := .empty }
  match r with
  | .harness spawner => Exhaustive.Harness.runProcess spawner cmd args cwd (deadline - now)
  | .portable => runPortable cmd args cwd deadline

/-- Whether the runner cannot tell an ending from a death by signal, so it does not verify it as an
exit: a status of 128 or more from the portable runner. -/
def Runner.unverified : Runner → Exhaustive.Harness.Ending → Bool
  | .portable, .exited n => n ≥ 128
  | _, _ => false

/-- How an image's run compares with the specification's observation. -/
inductive ImageVerdict where
  /-- The observation: the expected status, verified as an exit, the expected stderr and no
  stdout. -/
  | matches
  /-- It would match, but the runner does not verify its status as an exit (`Runner.unverified`):
  it may be a death by signal. -/
  | unverified
  | differs
  deriving BEq

/-- The verdict on one image's run against `expected` (an exit or a trap; anything else
differs). -/
def imageVerdict (runner : Runner) (expected : Exhaustive.Expected) (run : Exhaustive.Harness.Run) :
    ImageVerdict :=
  let ok := run.stdout.isEmpty && match expected with
    | .exit n => run.ending == .exited n && run.stderr.isEmpty
    | .trap n bytes => run.ending == .exited n && run.stderr.data == bytes.data
    | _ => false
  if !ok then .differs else if runner.unverified run.ending then .unverified else .matches

/-- `concrete build SOURCE -o out` in `dir`, bounded by `deadline`. -/
def runBuild (runner : Runner) (concrete : String) (dir : System.FilePath) (source : String)
    (deadline : Nat) : IO Exhaustive.Harness.Run :=
  runner.run concrete #["build", source, "-o", "out"] dir deadline

/-! ## The linked executable's feedback -/

/-- What the linked executable reports of a refusal, read from its own output (the first line of
its stderr, `Refusal.renderIn`'s form `CODE: message [rule NAME@REV, SITE, bytes A..B]`, SITE being
`PATH:LINE:COL` in a file): its exit
status, the diagnostic's code, the rule it cites and where it points. A source-file location is
classified by the kind of the token of the file that starts at the byte it names (`kindAtOffset`
over the checked route's stream; `-` when none). A corpus feature (`runCase`). -/
def nativeRefusalFeature (view : Option ParserView) (status : Nat) (stderr : String) : String :=
  let line := (stderr.splitOn "\n").headD ""
  let code := (line.splitOn ": ").headD ""
  let cite := match line.splitOn " [rule " with
    | [_, c] => c.splitOn ", "
    | _ => []
  let rule := cite.headD "-"
  let start := (cite.getLast?.bind fun last => match last.splitOn "bytes " with
    | [_, range] => ((range.splitOn "..").headD "").toNat?
    | _ => none)
  let site := match cite[1]?, start, view with
    | some s, some b, some v =>
      if s.startsWith "main.con:" then s!"file {kindAtOffset v b}" else (s.splitOn ":").headD s
    | some s, _, _ => (s.splitOn ":").headD s
    | none, _, _ => "-"
  s!"native exit {status} {code} {rule} at {site}"

/-- What the linked executable reports of an accepted program: how each image ended and the first
word of its stderr (a trap line's kind), `-` when stderr is empty. -/
def nativeImageFeature (backend : String) (run : Exhaustive.Harness.Run) : String :=
  let first := ((Exhaustive.text run.stderr).splitOn " ").headD ""
  let word := if first.isEmpty then "-" else first
  s!"native {backend} {run.ending.render} {word}"

/-- The linked executable on a refusal: its exit code, exact stderr (the refusal rendered against
the manifest and `source?`, the source the CLI loaded), empty stdout, no output; with its feature
(`nativeRefusalFeature`) when it ended. -/
def nativeRefused (runner : Runner) (concrete : String) (c : Case) (source : String)
    (refusal : Refusal) (source? : Option Source) (view : Option ParserView) (deadline : Nat) :
    IO (Option String × Option String) :=
  IO.FS.withTempDir fun dir => do
    if source == "main.con" then IO.FS.writeBinFile (dir / "main.con") ⟨c.source⟩
    if let some m := c.manifest then IO.FS.writeBinFile (dir / "Concrete.toml") ⟨m⟩
    let run ← runBuild runner concrete dir source deadline
    let expected := (refusal.renderIn { source := source?, manifest := c.manifest.map (⟨·⟩) }).push '\n'
    let feature := match run.ending with
      | .exited n => some (nativeRefusalFeature view n (Exhaustive.text run.stderr))
      | _ => none
    if run.ending == .timedOut then return (some s!"linked executable: no answer by the deadline", none)
    if run.ending == .exited refusal.exitCode.toNat && Exhaustive.text run.stderr == expected &&
        run.stdout.isEmpty && !(← (dir / "out").pathExists) then
      return (none, feature)
    return (some s!"linked executable: {run.ending.render}, stderr {repr (Exhaustive.text run.stderr)}; expected exit {refusal.exitCode}, stderr {repr expected}", feature)

/-- The linked executable on an acceptance: the build exits 0 and both images end with the
specification's observation; with each image's feature (`nativeImageFeature`). An image whose
ending the runner does not verify as an exit (`Runner.unverified`: a status of 128 or more on the
portable runner, which a death by signal also gives) is never counted as matching: if it would
match, it is returned in the count of unverified endings, so a crash is never taken for the
expected status (the Linux shard's harness runner, which reads the raw wait status, verifies
them). -/
def nativeAccepted (runner : Runner) (concrete : String) (c : Case)
    (expected : Exhaustive.Expected) (deadline : Nat) : IO (Option String × Array String × Nat) :=
  IO.FS.withTempDir fun dir => do
    IO.FS.writeBinFile (dir / "main.con") ⟨c.source⟩
    if let some m := c.manifest then IO.FS.writeBinFile (dir / "Concrete.toml") ⟨m⟩
    let build ← runBuild runner concrete dir "main.con" deadline
    if build.ending == .timedOut then
      return (some "linked executable: the build had no answer by the deadline", #[], 0)
    unless build.ending == .exited 0 do
      return (some s!"linked executable: the build ended {build.ending.render}, stderr {repr (Exhaustive.text build.stderr)}; expected {expected.render}", #[], 0)
    let mut features := #[]
    let mut unverified := 0
    for b in Exhaustive.Harness.backends do
      let image := dir / "out" / s!"{b}.exe"
      unless ← image.pathExists do return (some s!"linked executable: no {b} image", features, unverified)
      let run ← runner.run image.toString #[] dir deadline
      features := features.push (nativeImageFeature b run)
      match imageVerdict runner expected run with
      | .matches => pure ()
      | .unverified => unverified := unverified + 1
      | .differs =>
        let note := if runner.unverified run.ending then " (an exit status or a death by signal)" else ""
        return (some s!"linked executable: {b} image ended {run.ending.render}{note}, stderr {repr (Exhaustive.text run.stderr)}; expected {expected.render}", features, unverified)
    return (none, features, unverified)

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

/-- A path the linked executable can be given as its `SOURCE` argument and must refuse before it
reads anything: valid UTF-8 without NUL, not an option, and refused by admission. -/
def nativePath? (raw : Bytes) : Option (String × Refusal) := do
  let text ← String.fromUTF8? ⟨raw⟩
  guard (!text.isEmpty && !text.startsWith "-" && !raw.contains 0)
  match admitArgument ⟨raw⟩ with
  | .error r => some (text, r)
  | .ok _ => none

/-- The campaign state threaded through the cases. -/
structure State where
  rng : Rng
  report : Report := {}
  corpus : Array Case

/-- Add `fs` to `seen`; whether one was new. -/
def addFeatures (seen : Std.HashSet String) (fs : Array String) : Std.HashSet String × Bool :=
  fs.foldl (fun (seen, fresh) f => if seen.contains f then (seen, fresh) else (seen.insert f, true))
    (seen, false)

def runCase (o : Options) (runner : Option Runner) (s : State) (c : Case) :
    ExceptT String IO State := do
  let start ← IO.monoMsNow
  let deadline := start + o.caseMs
  let some (verdicts, features, problem, view) ← withinDeadline deadline (fun _ => judge id c)
    | throw s!"case {c.label} exceeded {o.caseMs} ms: source {hex c.source}"
  let mut report := { s.report with cases := s.report.cases + 1 }
  let (seen, fresh) := addFeatures report.features features
  report := { report with features := seen }
  let mut fresh := fresh
  if let some p := problem then
    report := report.disagree c.label p
    IO.println s!"DISAGREE {c.label}: {p}\n  source {hex c.source}\n  manifest {(c.manifest.map hex).getD "-"}"
  if c.source.size > uncheckedBytes then
    report := { report with classes := Report.count report.classes s!"unchecked not run (over {uncheckedBytes} bytes)" }
  for (route, v, _) in verdicts do
    let cls := match v with
      | .refused r => s!"{reprStr route} {ruleOf r}"
      | .accepted .. => s!"{reprStr route} accepted"
      | .noVerdict _ => s!"{reprStr route} no verdict"
    report := { report with classes := Report.count report.classes cls }
  -- The independent reference, on source files the CLI reads at its path without a manifest.
  if c.manifest.isNone && c.path == utf8 "main.con" && c.source.size > independentBytes then
    report := { report with independent := Report.count report.independent s!"not run (over {independentBytes} bytes)" }
  else if c.manifest.isNone && c.path == utf8 "main.con" then
    let some independent ← withinDeadline deadline (fun _ => judgeIndependent c)
      | throw s!"case {c.label} exceeded {o.caseMs} ms in the independent reference: source {hex c.source}"
    for (route, cls) in independent do
      match cls with
      | some k =>
        report := { report with independent := Report.count report.independent k }
        let (seen, new) := addFeatures report.features #[s!"independent {k}"]
        report := { report with features := seen }
        fresh := fresh || new
      | none =>
        let p := s!"{route}: the independent reference disagrees and no recorded finding explains it"
        report := report.disagree c.label p
        IO.println s!"DISAGREE {c.label}: {p}\n  source {hex c.source}"
  -- The linked executable on the CLI's route: every refusal, and the acceptances within the
  -- category's quota (size cases always). Its own reports are corpus features.
  let mut nativeFeatures : Array String := #[]
  if let (some concrete, some runner, none) := (o.concrete, runner, problem) then
    let cli := verdicts.head?.bind fun (_, v, _) => cliRefusal c.bytes v
    let chain := verdicts.head?.bind fun | (_, .refused r, _) => some r | _ => none
    match cli <|> chain, verdicts.head? with
    | some r, _ =>
      let key := if cli.isSome then "refused by the CLI's limits or policy" else "refused"
      report := { report with native := Report.count report.native key }
      let (p, feature) ← nativeRefused runner concrete c "main.con" r (readSource c.bytes) view deadline
      nativeFeatures := nativeFeatures ++ feature.toArray
      if let some p := p then
        report := report.disagree c.label p
        IO.println s!"DISAGREE {c.label}: {p}\n  source {hex c.source}"
    | none, some (_, .accepted .., some expected) =>
      let key := s!"accepted {c.category.name}"
      if c.category == .size || report.native.getD key 0 < o.nativeAccepted then
        report := { report with native := Report.count report.native key }
        let (p, features, unverified) ← nativeAccepted runner concrete c expected deadline
        nativeFeatures := nativeFeatures ++ features
        for _ in [0:unverified] do
          report := { report with
            native := Report.count report.native "image endings unverified (128 or more: an exit or a death by signal; portable runner)" }
        if let some p := p then
          report := report.disagree c.label p
          IO.println s!"DISAGREE {c.label}: {p}\n  source {hex c.source}"
    | _, _ => pure ()
  let (seen, freshNative) := addFeatures report.nativeFeatures nativeFeatures
  report := { report with nativeFeatures := seen }
  let elapsed := (← IO.monoMsNow) - start
  if elapsed > o.caseMs then throw s!"case {c.label} took {elapsed} ms, over {o.caseMs} ms"
  if elapsed > report.slowestMs then report := { report with slowestMs := elapsed, slowest := c.label }
  if c.category == .size then
    let v := match verdicts.head? with
      | some (_, .accepted _ o, _) => s!"accepted {o}"
      | some (_, v, _) => v.render
      | none => "-"
    let pinned := (c.pinned.map fun p => s!" (by construction: {p.render})").getD ""
    report := { report with sizes := report.sizes.push s!"{c.label} ({c.source.size} bytes, {elapsed} ms): {v}{pinned}" }
  let grow := (fresh || freshNative) && s.corpus.size < 1024 && c.category != .size
  if grow && freshNative && !fresh then report := { report with nativeGrown := report.nativeGrown + 1 }
  let corpus := if grow then s.corpus.push c else s.corpus
  return { s with report, corpus }

/-- The known SSA-work case: `return 42 + 0 + … + 0` with 240 additions on the unchecked route at
the production SSA work limit, refused at that limit; its time is recorded (`uncheckedBytes`). -/
def runKnownSSA (o : Options) : ExceptT String IO String := do
  let source := utf8 "fn main() -> u8 { return 42" ++ repeated 240 (utf8 " + 0") ++ utf8 "; }\n"
  let start ← IO.monoMsNow
  let some verdict ← withinDeadline (start + o.caseMs) (fun _ =>
      match (⟨⟨utf8 "main.con"⟩, none, ⟨source⟩⟩ : BuildBytes).load with
      | .error r => r.render
      | .ok loaded =>
        let passes := production (productionProfile .lcb target (ssaWorkOf loaded.resolution.settings) (imageStackBytesOf loaded.resolution.settings))
        match carriers passes .unchecked loaded.input.stageSource with
        | .ok _ => "accepted"
        | .error f => (f.toRefusal .lcb).render)
    | throw s!"240 additions on the unchecked route: no answer within {o.caseMs} ms"
  return s!"240 additions, unchecked route, production SSA work limit (known: unchecked lowering time grows superlinearly, unmetered by the SSA work limit): {(← IO.monoMsNow) - start} ms, {verdict}"

/-- The deep-nesting case: the linked executable alone at nesting `deepNesting`, which must give the
CLI's source-limit refusal computed in Lean (`cliRefusal`; the Lean legs do not run the chain at
this depth). Returns the record line and the difference, if any. -/
def runDeepNesting (o : Options) (runner : Runner) (concrete : String) :
    ExceptT String IO (String × Option String) := do
  let c : Case := { source := nested deepNesting deepNesting, label := s!"nesting {deepNesting}",
                    category := .size }
  let some refusal := cliRefusal c.bytes (.noVerdict "the chain is not run at this depth")
    | throw s!"nesting {deepNesting}: the CLI's source limits do not refuse it"
  let deadline := (← IO.monoMsNow) + o.caseMs
  let (p, _) ← nativeRefused runner concrete c "main.con" refusal (readSource c.bytes) none deadline
  return (s!"nesting {deepNesting} (linked executable alone): expected {refusal.render}", p)

def runCampaign (o : Options) (fixtures : Array (String × Bytes))
    (runner : Option Runner) : ExceptT String IO Report := do
  let mut s : State := { rng := ⟨o.seed⟩, corpus := fixtures.map fun (name, b) => { source := b, label := name } }
  -- The fixed prefix: every mutator on each prefix fixture, every mutator on the manifest beside
  -- the first fixture, and the size cases.
  let mut queue : Array Case := #[]
  for (name, b) in fixtures.filter (prefixFixtures.contains ·.1) do
    for m in Mutator.all do
      let (x, r) := m.apply s.rng b
      s := { s with rng := r }
      queue := queue.push { source := x, label := s!"{name}+{m.name}", category := .source }
  if let some (name, b) := fixtures.find? (·.1 == "tests/slice0/answer.con") then
    queue := queue.push { source := b, manifest := some validManifest, label := s!"{name} with manifest",
                          category := .manifest }
    for m in Mutator.all do
      let (x, r) := m.apply s.rng validManifest
      s := { s with rng := r }
      queue := queue.push { source := b, manifest := some x, label := s!"{name} with manifest+{m.name}",
                            category := .manifest }
  queue := queue ++ sizeCases
  let total := queue.size + o.cases
  for index in [0:total] do
    let c ← if h : index < queue.size then pure queue[index] else do
      let (base, r) := s.rng.pick s.corpus
      let (k, r) := r.below 3
      let mut x := base.source
      let mut r := r
      let mut names : Array String := #[]
      for _ in [0:k + 1] do
        let (m, r') := r.pick Mutator.all
        let (y, r'') := m.apply r' x
        x := y; r := r''; names := names.push m.name
      s := { s with rng := r }
      let joined := "+".intercalate names.toList
      pure { base with source := x, label := s!"{base.label}+{joined}", category := .tail }
    if (index + 1) % 25 == 0 then
      IO.eprintln s!"frontend-fuzz progress {index + 1}/{total}"
      (← IO.getStderr).flush
    s ← runCase o runner s c
  let mut report := s.report
  report := { report with known := report.known.push (← runKnownSSA o) }
  if let (some concrete, some runner) := (o.concrete, runner) then
    let (line, p) ← runDeepNesting o runner concrete
    report := { report with sizes := report.sizes.push line }
    if let some p := p then
      report := report.disagree s!"nesting {deepNesting}" p
      IO.println s!"DISAGREE nesting {deepNesting}: {p}"
  -- Paths: mutations of production paths; the refused ones on the linked executable.
  let paths := #[utf8 "main.con", utf8 "tests/slice0/answer.con", utf8 "src/a.con"]
  let mut rng := s.rng
  for i in [0:o.cases] do
    let (base, r) := rng.pick paths
    let (piece, r) := r.pick pathAlphabet
    let (x, r) := insertRandom r base piece
    let (k, r) := r.below 4
    let x := if k == 0 then x.extract 0 (i % (x.size + 1)) else x
    rng := r
    report := { report with pathCases := report.pathCases + 1 }
    if let some p := judgePath x then
      report := report.disagree "path" p
      IO.println s!"DISAGREE path: {p}"
    if let (some concrete, some runner, some (text, refusal)) := (o.concrete, runner, nativePath? x) then
      report := { report with native := Report.count report.native "paths" }
      let deadline := (← IO.monoMsNow) + o.caseMs
      let (p, feature) ←
        nativeRefused runner concrete { source := #[], label := "path" } text refusal none none deadline
      report := { report with nativeFeatures := (addFeatures report.nativeFeatures feature.toArray).1 }
      if let some p := p then
        report := report.disagree s!"path {hex x}" p
        IO.println s!"DISAGREE path {hex x}: {p}"
  return { report with corpus := s.corpus.size }

/-! ## The planted control -/

/-- An otherwise valid file with an overlong encoding of `/` in a line comment, and the offset of
the decoder's refusal: the first byte no well-formed sequence has there, the lead `C0` of the
two-byte form, and the second byte of the three- and four-byte forms (`E0` requires `A0`–`BF`
next, `F0` requires `90`–`BF`; the independent reference's finding F3). -/
def plantedInputs : Array (String × Bytes × Nat) :=
  let program := utf8 "fn main() -> u8 { return 20 + 22; } //"
  #[("two-byte", #[0xC0, 0xAF], 0), ("three-byte", #[0xE0, 0x80, 0xAF], 1),
    ("four-byte", #[0xF0, 0x80, 0x80, 0xAF], 1)].map
    fun (name, seq, shift) => (name, program ++ seq ++ utf8 "\n", program.size + shift)

/-- The original refusal's rule and start offset (`Lexed@2` at the decoder's offset) and a
disagreement of `judge` under the plant in which the planted side accepts with exit 42. -/
def plantedControl (name : String) (source : Bytes) (offset : Nat) : ExceptT String IO Unit := do
  let c : Case := { source, label := s!"planted {name}" }
  match (compiled c.bytes .checked).1 with
  | .refused r =>
    match r.reference with
    | some (rule, .file span) =>
      unless rule.val == ⟨``ConcreteSpec.Core.Slice0Rules.Lexed, 2⟩ && span.startOffset == offset do
        throw s!"planted {name}: the original refusal is {r.render}, not Lexed@2 at byte {offset}"
    | _ => throw s!"planted {name}: the original refusal {r.render} has no file location"
  | v => throw s!"planted {name}: the original input is not refused: {v.render}"
  match (compiled (c.bytes plantOverlong) .checked).1 with
  | .accepted _ o =>
    unless o.startsWith "exit 42 " do throw s!"planted {name}: the planted side accepts with {o}"
  | v => throw s!"planted {name}: the planted side does not accept: {v.render}"
  let (_, _, problem, _) := judge plantOverlong c
  unless problem.isSome do throw s!"planted {name}: the comparison does not report the planted acceptance"

/-- The over-limit class pins its location: on `return` of a 1,025-digit literal the existing side
refuses with `WithinLimit@1` at the 1,025th digit (byte 25 + 1,024, by construction), which
`overLimit` accepts; the same refusal one byte later it refuses. -/
def overLimitControl : Except String Unit := do
  let head := utf8 "fn main() -> u8 { return "
  let bytes := (head ++ repeated 1025 (utf8 "1") ++ utf8 "; }\n").toList
  let theirs := ConcreteChecks.IndependentSpec.Compare.existing .checked bytes
  match theirs with
  | .refused rule q none =>
    unless q == head.size + Concrete.Lex.integerDigitLimit do
      throw s!"over-limit control: the existing side refuses at byte {q}, not at the 1,025th digit"
    unless overLimit bytes theirs do
      throw "over-limit control: the over-limit class does not accept the refusal at the predicted digit"
    if overLimit bytes (.refused rule (q + 1) none) then
      throw "over-limit control: the over-limit class accepts the refusal one byte past the predicted digit"
  | _ => throw "over-limit control: the existing side does not refuse a 1,025-digit literal"

/-! ## The runner controls -/

/-- On every platform the portable runner stops `sleep 30` at a 300 ms deadline, as timed out,
within 5 s; and a process that dies by `SIGABRT` (this executable under `--abort-self`, which
a separate `kill` signals) is never judged to match an expected exit 134: the portable runner reports
it as status 134 and the verdict is unverified (`imageVerdict`), and the harness runner reports
the signal; and stopping the group of a child already reaped (`killGroupOf`) is not an error. Where the harness runner runs, both runners give the same ending and output on one
refused build. -/
def runnerControls (runner : Runner) (concrete : String) : ExceptT String IO String := do
  let start ← IO.monoMsNow
  let slept ← IO.FS.withTempDir fun dir => runPortable "sleep" #["30"] dir (start + 300)
  let took := (← IO.monoMsNow) - start
  unless slept.ending == .timedOut && took < 5000 do
    throw s!"portable runner: sleep 30 at a 300 ms deadline ended {slept.ending.render} after {took} ms"
  let self := (← IO.appPath).toString
  let abort (r : Runner) : IO Exhaustive.Harness.Run := IO.FS.withTempDir fun dir => do
    r.run self #["--abort-self"] dir ((← IO.monoMsNow) + 10000)
  let aborted ← abort .portable
  unless aborted.ending == .exited 134 do
    throw s!"portable runner: a death by SIGABRT ended {aborted.ending.render}, not as status 134"
  unless imageVerdict .portable (.exit 134) aborted == .unverified do
    throw "portable runner: a death by SIGABRT is not left unverified against an expected exit 134"
  -- A group already gone (the child reaped, nothing left in its group) is not an error.
  let reaped ← IO.Process.spawn
    { cmd := "true", stdin := .null, stdout := .null, stderr := .null, setsid := true }
  discard reaped.wait
  try killGroupOf reaped
  catch e => throw s!"portable runner: stopping an already reaped child's group failed: {e}"
  match runner with
  | .portable =>
    return s!"portable (no /proc/thread-self, or --portable); it stopped sleep 30 at a 300 ms deadline in {took} ms and left a death by SIGABRT unverified"
  | .harness _ =>
    let refused := utf8 "fn main() -> u8 { return 20 + ; }\n"
    let build (r : Runner) : IO Exhaustive.Harness.Run := IO.FS.withTempDir fun dir => do
      IO.FS.writeBinFile (dir / "main.con") ⟨refused⟩
      runBuild r concrete dir "main.con" ((← IO.monoMsNow) + 60000)
    let killed ← abort runner
    unless killed.ending == .signaled 6 && imageVerdict runner (.exit 134) killed == .differs do
      throw s!"harness runner: a death by SIGABRT ended {killed.ending.render}, judged as an exit 134"
    let a ← build runner
    let b ← build .portable
    unless a.ending matches .exited 1 do
      throw s!"runner control: the refused build ended {a.ending.render}, not exit 1"
    unless a.ending == b.ending && a.stdout.data == b.stdout.data && a.stderr.data == b.stderr.data do
      throw s!"the harness and portable runners differ on a refused build: {a.ending.render} {repr (Exhaustive.text a.stderr)}; {b.ending.render} {repr (Exhaustive.text b.stderr)}"
    return s!"harness (/proc); the portable runner stopped sleep 30 at a 300 ms deadline in {took} ms and left a death by SIGABRT unverified, the harness runner reported it as signal 6, and both runners agree on a refused build"

/-! ## Options and entry point -/

def natOption (name v : String) (bound : Nat) : Except String Nat :=
  match v.toNat? with
  | some n => if n < bound then .ok n else .error s!"{name} {v} is not below {bound}"
  | none => .error s!"{name} {v} is not a natural number"

def parseArgs : List String → Options → Except String Options
  | [], o => .ok o
  | "--seed" :: v :: rest, o => do
    parseArgs rest { o with seed := (← natOption "--seed" v (2 ^ 64)).toUInt64 }
  | "--cases" :: v :: rest, o => do parseArgs rest { o with cases := ← natOption "--cases" v (2 ^ 20) }
  | "--case-ms" :: v :: rest, o => do
    let ms ← natOption "--case-ms" v (2 ^ 31)
    if ms == 0 then .error "--case-ms 0 admits no case" else parseArgs rest { o with caseMs := ms }
  | "--native-accepted" :: v :: rest, o => do
    parseArgs rest { o with nativeAccepted := ← natOption "--native-accepted" v (2 ^ 20) }
  | "--concrete" :: v :: rest, o => parseArgs rest { o with concrete := some v }
  | "--portable" :: rest, o => parseArgs rest { o with portable := true }
  | a :: _, _ => .error s!"unknown argument {a}"

def campaign (args : List String) : Concrete.CheckAnswer.Check Unit := do
  let o ← match parseArgs args {} with
    | .ok o => pure o
    | .error e => Concrete.CheckAnswer.fail e
  let dir : System.FilePath := "tests/slice0"
  let entries ← (← dir.readDir).filterM fun e => pure (e.path.extension == some "con")
  let names := (entries.map (·.fileName)).qsort (· < ·)
  let fixtures ← names.mapM fun (n : String) => do
    return (s!"tests/slice0/{n}", (← IO.FS.readBinFile (dir / n)).data)
  Concrete.CheckAnswer.require (!fixtures.isEmpty) "no production fixtures under tests/slice0"
  -- The kernel controls' inlined answer source is the production fixture's bytes.
  let answer ← IO.FS.readBinFile (dir / "answer.con")
  Concrete.CheckAnswer.require
    (ConcreteChecks.StageInterfaces.Slice0Bytes.answer.source.data == answer.data)
    "ConcreteChecks.StageInterfaces.Slice0Bytes.answer differs from tests/slice0/answer.con"
  for (name, source, offset) in plantedInputs do plantedControl name source offset
  IO.println s!"frontend-fuzz planted overlong acceptance (two-, three- and four-byte) caught after the original refusal's rule and offset"
  if let .error e := overLimitControl then Concrete.CheckAnswer.fail e
  IO.println s!"frontend-fuzz over-limit class pinned to the predicted digit (WithinLimit@1 one byte later refused)"
  -- A relative `--concrete` is resolved here: the harness runner takes absolute paths only.
  let o := { o with concrete := ← o.concrete.mapM fun c => return (← IO.FS.realPath c).toString }
  let report ← IO.FS.withTempDir fun work => do
    let runner ← match o.concrete with
      | none => pure none
      | some concrete => do
        let runner ← if !o.portable && (← System.FilePath.pathExists "/proc/thread-self/comm") then
            Runner.harness <$> Exhaustive.Harness.Spawner.new work
          else pure .portable
        IO.println s!"frontend-fuzz runner: {← runnerControls runner concrete}"
        pure (some runner)
    runCampaign o fixtures runner
  let sorted (m : Std.HashMap String Nat) :=
    ", ".intercalate ((m.toList.map fun (k, n) => s!"{k}={n}").toArray.qsort (· < ·)).toList
  IO.println s!"frontend-fuzz seed {o.seed}: {report.cases} source cases ({sizeCases.size} size cases) from {fixtures.size} fixtures, corpus {report.corpus} ({report.nativeGrown} added on a new linked-executable feature alone), {report.pathCases} path cases, {report.features.size} front-end features, {report.nativeFeatures.size} linked-executable features, slowest {report.slowestMs} ms ({report.slowest})"
  IO.println s!"frontend-fuzz outcome classes: {sorted report.classes}"
  IO.println s!"frontend-fuzz independent reference: {sorted report.independent}"
  IO.println s!"frontend-fuzz linked executable: {if o.concrete.isSome then sorted report.native else "not run (no --concrete)"}"
  IO.println s!"frontend-fuzz linked-executable features: {", ".intercalate (report.nativeFeatures.toArray.qsort (· < ·)).toList}"
  for line in report.sizes do IO.println s!"frontend-fuzz size {line}"
  for line in report.known do IO.println s!"frontend-fuzz known {line}"
  for (label, p) in report.disagreements do IO.println s!"frontend-fuzz disagreement {label}: {p}"
  Concrete.CheckAnswer.require report.disagreements.isEmpty
    s!"{report.disagreements.size} disagreements (findings for ISSUES.tsv)"

/-- The runner controls' process that dies by `SIGABRT` (`--abort-self`): a separate `kill`
sends the signal to this process, which writes nothing and does not exec, so either runner sees it
under the name it started with. If the signal does not arrive within 5 s it exits 0, which the
controls refuse. -/
def abortSelf : IO UInt32 := do
  let kill ← IO.Process.spawn
    { cmd := "kill", args := #["-ABRT", toString (← IO.Process.getPID)], stdin := .null,
      stdout := .null, stderr := .null }
  discard kill.wait
  IO.sleep 5000
  return 0

/-- The check's answer, then the process ends at once: a case past its deadline keeps its
thread, which must not hold the exit. `--abort-self` is the runner controls' dying process
(`abortSelf`). -/
def main (args : List String) : IO UInt32 := do
  if args == ["--abort-self"] then return ← abortSelf
  let code ← Concrete.CheckAnswer.check (campaign args)
  IO.Process.exit code.toUInt8

end FrontendFuzz

def main (args : List String) : IO UInt32 := FrontendFuzz.main args
