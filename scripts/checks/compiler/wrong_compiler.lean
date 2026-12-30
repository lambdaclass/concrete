import Lean.Elab.ParseImportsFast

/-!
# Wrong-compiler catalogue for slice 0 (owner, 2026-12-09; ROADMAP R-0757)

Each mutant is one small, plausible miscompilation: one or more exact source sites of the
compiler (or of its pinned LCB dependency) replaced by others. The runner applies one mutant at
a time in a scratch worktree of the revision under test, then records what stops it:

1. the seal (`scripts/checks/stage_interfaces.sh`), which pins 22 interface files byte for byte
   and reports its verdict through the answer channel (`answerClass`): 0 holds, 1 changed, any
   other run `INCOMPLETE`;
2. the theorem build, for every mutant: `lake build` of `theoremTargets`, the modules stating the
   headline theorems and the CLI. A failure without a Lean error at a source position is Lake's
   (`lakeClass`): `INCOMPLETE`. If it fails with one, nothing else runs. For a control that is a failed
   control; otherwise the verdict is `killed: build` only when some error that is not a linter's
   lies inside a theorem's own source range as Lean records it (`theoremKill`: Lean's declaration
   and command ranges of the mutant's source, printed by `declaration_ranges.lean` at the site
   `runner:ranges`; never a backward search for a declaration line), and `INCOMPLETE` otherwise,
   an error in an `example`, a `#check` or no range included, or with the ranges unavailable;
3. otherwise `lake build` of the default targets, which adds the kernel-evaluated fixtures of
   `Concrete.Certificate` and `ConcreteChecks`; a failure there names `fixtures` when its errors
   lie in a declaration's or a command's Lean range (`fixtureKill`; otherwise `INCOMPLETE`), and for a
   control it is `CONTROL FAILED` before any row or witness runs. Then `lake build concrete`,
   which the theorem build has already built: a failure there is a tool's (`INCOMPLETE`);
4. the registered rows: `scripts/checks/compiler/tests.sh rows` on the checkout's own
   `tests/manifest.tsv` (every row through the registered emitter and both native backends, the
   CLI cases, the manifest controls and the dual-route harness). A failing check names `rows`,
   unless the run stopped because the mutant refuses to build a row;
5. the witness rows: `tests.sh rows` again, with `CONCRETE_TEST_MANIFEST` naming a copy of the
   manifest whose first rows are the mutant's witness rows and with the controls skipped, so a
   witness row never decides whether a registered check passes. The gate stops at the first row the
   compiler refuses, so the witness rows it had not begun run again in a further pass, until each
   has been begun;
6. the mutant's CLI witnesses: `concrete build` on a witness source, both backends, compared with
   the observation the pristine compiler gives.

The default is inverted (round 8): a mutant is killed only on positive evidence, the detection
signature of a specific check produced by that check itself through a structured channel, and
recorded with the verdict (`Verdict.signature`): the theorem build's Lean errors in named
theorems, the seal's reported answer 1, the default build's errors in named declarations, and
the rows' records of rows that differ and of checks that recorded their failure (`readRows`).
Every other outcome (a missing executable, a launch or limit failure, a helper's exception, an
unreadable file, an unrecognised status or record) is `INCOMPLETE`, never a kill or a difference.

`tests.sh` is read from statuses and classes it records, never from its output: it appends outcome
records to the file `CONCRETE_TEST_OUTCOMES` names (`record_outcome`, `check_failed`,
`lib/slice0_common.sh`), and its exit status 3 means INCOMPLETE (a bounded run did not finish, a
command never ran, or a tool failed: `bounded_tool`, `lib/bounded.sh`); any status but 0 and 1 is
INCOMPLETE (`gateClass`). A row's emit status, as the emitter reported it (`slice0_bir.lean`: 19
the compiler refuses, 1 and 10 to 18 an observation differs, any other says nothing; `emitClass`),
its native build status and its judged runs decide its class (`rowClass`); a run is judged only
when the watchdog started the executable itself and reports that it ran and ended by itself
(`bounded_run -m`; round 9: a signal the watchdog does not credit to the program, such as an
external SIGKILL, and a 126 or 127 the loader or an interpreter may have written are
`interrupted`, never the program's status). A check reports its failure only when its comparison
ran and found a difference (`bounded_compare`: `cmp`/`diff` exit 1 with both inputs read); any
other status of a comparison or a digest is a tool failure (exit 3), the nested dual-route
harness's included (`bounded_nested_class`: its exit 1 is a failure only with the labels of its
failed checks). A public
CLI build of a row is recorded by its class (`cli_class` in `lib/slice0_common.sh`, read as
`CliClass`), never by its exit status, which is 2 for a limit and for a tool failure alike: a
refusal with a public code other than `TOOL-FAILURE`, the replay comparison's refusal, a tool
failure (any other `TOOL-FAILURE`, such as a failed link, or a failure without a coded
diagnostic) or a timeout. A timeout, a lost run, a tool failure or a native build that fails makes
the verdict `INCOMPLETE`, never a refusal or a kill. The same holds for the CLI witnesses
(`observeCli`, classed by `cliClass`, the same rule).

Every process the runner starts during a measurement goes through one wrapper, `Exec.tool`, at a
site registered in `toolSites`, and is read through a classifier (`ToolClass`); a tool failure or
a timeout at any site is `INCOMPLETE`. The shell gates do the same through `bounded_tool`, at the
shell sites of the same registry. Both name a fresh answer file in `BOUNDED_ANSWER`, and a check's
status is its answer only when the check wrote it there (`Concrete.CheckAnswer`, which reports
only a check that ran to a verdict; the seal; `answerClass`), and a witness program's status is its
observation only when the watchdog that started it wrote that it ran and ended by itself
(`programClass`: `interrupted` otherwise).
`CONCRETE_TOOL_FAULT=SITE` injects a failure of the kind
`CONCRETE_TOOL_FAULT_KIND` names (`FaultKind`) at SITE in both, classed by the site's own
classifier.

The verdict names the registered checks that fail (`seal`, `fixtures`, `rows`) and what the mutant
does to programs (`Effect`): a different observation (`miscompiles`), a compile-time refusal of a
program the pristine compiler accepts (`REFUSES A VALID PROGRAM`, naming the refusing validator
or public code). A failed build that is not the compiler's refusal is a tool failure
(`INCOMPLETE`), a crash of the CLI included. A refusal is reported as that outcome and never as a
kill, with the checks that also fail
named after it: it is the mutant's own behaviour change, which the headline theorems (stated for
successful runs) allow. A mutant that miscompiles while every registered check passes is a
`SURVIVOR`. A mutant stopped only by the seal or the fixtures is reported as such: those checks
pin bytes and outputs of particular programs, so the theorems themselves admit it.
The `pristine` entry is the positive control: no change, every step above must pass and every
witness of the catalogue must match. Every control (`control`, the pristine one included) must
get its required verdict and evidence (`evidenced`: from the named witness's own observation
(`Observed`), never another witness's or a registered row's text; C2's is the structured record
that the replay comparison refused `chain`, `Evidence.replayRefused`; a run without that evidence
is `INCOMPLETE`, as it shows nothing about the control), with the seal and both builds passing and
the rows meeting its rows requirement (`RowsRequirement`: passing, or for C2 stopped by the replay
refusal), on every path a measurement can end (`controlled`): a planted survivor must be reported
as one, and a planted replay difference must be refused by the replay comparison's own message
on C2's witness `chain`. A control whose seal or
build fails, or that ends with any other final verdict, is `CONTROL FAILED`, and the run exits 2.
The rules are checked by controls when this file elaborates (`Controls`).

`--enumeration` runs the planted bugs of the exhaustive enumeration (`plants`, ROADMAP R-0756)
instead of the catalogue: a miscompilation in each backend, taken from the catalogue, and a bug in
the specification's evaluator. For each, it runs one named program of the enumeration through the
exhaustive harness's own `run` subcommand, before and after the patch, in a scratch worktree. The bug
is caught only when the harness exits 0 with the stated passing line before and exits 1 with the
stated `MISMATCH` line after, which differs from it in exactly the wrong result the plant names
(`Plant.verdict`); a missing image, or any other change, is not a catch. An observation that the harness's
own trace validation refuses (its `trace` subcommand) makes the plant `INCOMPLETE`. It checks that the comparison sees these three bugs, and nothing about
other bugs.

Usage, from the repository root inside `nix develop`, after `lake build` and `lake build concrete`:

    lean --run scripts/checks/compiler/wrong_compiler.lean --check
    lean --run scripts/checks/compiler/wrong_compiler.lean --list
    lean --run scripts/checks/compiler/wrong_compiler.lean --tool-controls [SITE...]
    lean --run scripts/checks/compiler/wrong_compiler.lean [--jobs N] [--out DIR] [--resume] [ID...]
    lean --run scripts/checks/compiler/wrong_compiler.lean --enumeration [ID...]

The runner imports only Lean's core and refuses to start under `lake env` (`lakeEnvironment`):
every process it starts inherits its environment, and `lake env`'s `LEAN_PATH` and `PATH` would
put the checkout's build behind every gate's own, so a gate in a mutant's slot could import a
module or run a binary of the checkout, and Lake run against a missing workspace (`FaultKind.lake`)
would still find the checkout's modules.
`--check` confirms, without building, that every mutant's site occurs exactly once at the
checkout, that every registered shell tool site is invoked exactly once in its file and every
site literal of its code is registered (`siteProblems`, reading the code through `shellCode`),
that a witness program's status is read only when it ran and ended by itself (`launchControl`,
on real processes), that a build error is credited to a theorem only inside its own Lean range
(`rangesControl`, a scratch Lake package), that the harness's trace validation accepts the plant
controls' observations and refuses an inconsistent wait status (`traceControl`), and that the tool identity changes with the CLI's environment inputs (`toolIdentityControl`). A run creates (or reuses) two scratch worktrees under `DIR` (default
`.lake/wrong-compiler`, excluded from the copy of `.lake`), resets each from the checkout's `HEAD`
and its `.lake` before every mutant, and writes the logs under `DIR/results`. Every result is
appended to `DIR/results/results.tsv` as one row carrying its key: the commit and tree it
measured, the host target and the SHA-256 of the tool identity (`toolIdentity`, written to
`DIR/results/tools-DIGEST.txt`; it covers the CLI's environment inputs and the native tool
policy's contents). The file is never rewritten. It is refused, and the run does not start, when
its header differs, when its last row has no newline (an interrupted append) or when any row is
malformed (`parseResult`: thirteen fields, a verdict of a form the runner writes, a signature of
the form its verdict gives, `signatureForm`). A run refuses to start when a tracked file differs from
`HEAD`: the worktrees measure `HEAD`, and the registry and the runner are files of that tree, so
the tree fixes the compiler, the mutant definitions and the verdict rules a row was measured with.
The worktrees can be removed (`git worktree remove --force DIR/slotN`) after a run; the next run
recreates them. Every step runs under the gates' watchdog (`bounded`, see `limits`); a step that
does not finish makes the verdict `INCOMPLETE`, never a kill or a pass.
`--resume` takes, for each mutant, its latest row in `results.tsv` (failed attempts included) and
skips the mutant only when that row has the current commit, tree, host and tool identity and its
verdict is final (not `INCOMPLETE`, `HARNESS ERROR` or `CONTROL FAILED`) (`reusable`); the
controls, the pristine one included, always rerun (a row does not keep a witness's own
observation, which a control's evidence is). `--jobs` (default 2, at most 2 under CLAUDE.md's limit on concurrent heavy runs) is
the number of mutants built at once. Every Lean process runs with the caller's
`LEAN_NUM_THREADS` when it is 1 to 4, else 4 (`leanThreads`), so `LEAN_NUM_THREADS=2` with two jobs
keeps a run to 4 threads.
`--tool-controls` runs, for each shell tool site (or those named), the gate entry that reaches it
with its registered failure (`ToolSite.fault`) injected there, and requires exit 3 with the site's
`tool-failed` record (`toolControls`); the runner's own sites are controlled when this file
elaborates.
The results table and its reading are in `docs/slice0/WRONG_COMPILER.md`.
-/

open System

namespace WrongCompiler

/-- A program the mutant should change, run as a `concrete build` witness or as a row of the
witness pass's manifest (a separate `tests.sh` run after the registered rows; a witness row never
decides whether a registered check passes). -/
inductive Witness where
  /-- `concrete build` of `source`, both backends; `expected` is the pristine observation. -/
  | cli (name source expected : String)
  /-- A manifest row `wc_NAME con:tests/wrong_compiler/NAME.con EXPECT slice0`. -/
  | row (name source expect : String)

/-- Replace the single occurrence of `old` in `file` (relative to the repository root) by `new`. -/
structure Patch where
  file : String
  old : String
  new : String

/-- What a control's run of the registered rows (`tests.sh rows`) must show (`controlled`). -/
inductive RowsRequirement where
  /-- The rows pass. -/
  | pass
  /-- The rows stop, and fail for nothing else, at the compiler's refusal of a registered row's
  public CLI build with exactly this class (`CliClass` as `cli_class` writes it: the rows field
  `FAIL (exit 1): stopped at the compiler's refusal of row NAME (cli CLASS)`, `rowsStopped`). -/
  | stoppedBy (cliClass : String)

/-- What a control's named witness must itself show (`Verdict.observed`, `evidenced`). -/
inductive Evidence where
  /-- Its observation (the statuses its programs ran with, or the refusal of its build) contains
  this text. -/
  | observed (text : String)
  /-- Its own `concrete build` was refused by the replay comparison: the structured class
  `CliClass.replayDiffers` its build was classed with (`CliClass.ofExit`), not a text. -/
  | replayRefused

/-- A control's requirement: the prefix its verdict must have, its evidence, and what its
registered rows must show. The evidence is a witness of the control and what that witness's own
observation must show (`Evidence`, `Verdict.observed`), never another witness's or a registered
row's; `none` requires that no witness changes. -/
structure Control where
  verdict : String
  evidence : Option (String × Evidence)
  rows : RowsRequirement := .pass

structure Mutant where
  id : String
  stage : String
  intent : String
  /-- The exact edits, applied in order; each `old` must occur exactly once in its file at that
  point. A mutant with several patches is one miscompilation spread over several sites (or two
  mutants combined, to see what stops the pair). -/
  patches : List Patch
  /-- Further edits for one host target (`hostTarget`) each, applied after `patches` on that host
  only: the same fault at the site that host's build runs (C1, whose LCB body goes through a
  different printer on each host). A mutant that has them names every supported host (`hosts`,
  `check`). -/
  hostPatches : List (String × List Patch) := []
  witnesses : List Witness := []
  /-- The theorem or check the catalogue expected to stop the mutant (the verdict is measured). -/
  expected : String
  /-- For a control: its requirement (`Control`), or the run fails (`CONTROL FAILED`,
  `controlled`). The pristine control must be `control ok` with every witness the same and the
  rows passing; the planted survivor must be reported `SURVIVOR` with the planted value and the
  rows passing; the replay-difference control must be refused by the replay comparison's own
  refusal, on its CLI witness and on the registered rows, which it stops at a row's public CLI
  build (`replay-differs`), not by an earlier check. -/
  control : Option Control := none

/-- The edits of `m` on the host target `host`: `patches`, then that host's `hostPatches`. -/
def Mutant.patchesOn (m : Mutant) (host : String) : List Patch :=
  m.patches ++ ((m.hostPatches.lookup host).getD [])

/-- The host targets the runner supports (`hostTarget`). -/
def hosts : List String := ["x86_64-linux", "aarch64-linux", "aarch64-macos"]

/-! ## Witness programs -/

def lit255 : Witness :=
  .cli "lit255" "fn main() -> u8 { return 255; }\n" "lcb exit 255 stderr 0; llvm exit 255 stderr 0"

def leadingZero : Witness :=
  .cli "leading_zero" "fn main() -> u8 { return 042; }\n"
    "refused 1: SYNTAX: syntax error: leading zero in decimal integer at byte 26 [rule ConcreteSpec.Core.Slice0Rules.Lexed@2, tests/wrong_compiler/leading_zero.con:1:27, bytes 26..27]"

def unreachable : Witness :=
  .cli "unreachable" "fn main() -> u8 { return 1; return 2; }\n"
    "refused 1: CORE-CHECK: checker refusal: unreachable code (STMT-14) at 1:29, bytes 28..37 [rule ConcreteSpec.Core.Slice0Rules.ReachableBody@1, tests/wrong_compiler/unreachable.con:1:29, bytes 28..37]"

def chain : Witness :=
  .cli "chain" "fn main() -> u8 {\n    let a: u8 = 7;\n    let b: u8 = a + 1;\n    return b;\n}\n"
    "lcb exit 8 stderr 0; llvm exit 8 stderr 0"

def lets : Witness :=
  .cli "lets" "fn main() -> u8 {\n    let a: u8 = 10;\n    let b: u8 = a + 1;\n    let c: u8 = b + a;\n    return c;\n}\n"
    "lcb exit 21 stderr 0; llvm exit 21 stderr 0"

/-- A residual addition on the unchecked route: the checked route refuses it statically. -/
def residualTrap : Witness :=
  .row "residual_trap" "fn main() -> u8 {\n    let a: u8 = 200;\n    return a + 100;\n}\n"
    ("trap arithmeticOverflow 0 " ++
      "636f6e63726574653a20747261703a206f766572666c6f772061742074657374732f77726f6e675f636f6d70696c65722f726573696475616c5f747261702e636f6e3a333a31342028736974652031290a")

/-- A residual addition that fits, then one that overflows, on the unchecked route. An `exit`
row runs the checked route, where every addition is discharged, so a row that must reach the
residual path is a trap row: `a + 55` is a residual addition whose result (255) fits and flows
into `b + 1`, which traps at slot 2. A local bound to a literal reaches the SSA producer as that
literal, so `a` is bound to an addition. -/
def residualFits : Witness :=
  .row "residual_fits" "fn main() -> u8 {\n    let a: u8 = 100 + 100;\n    let b: u8 = a + 55;\n    return b + 1;\n}\n"
    ("trap arithmeticOverflow 2 " ++
      "636f6e63726574653a20747261703a206f766572666c6f772061742074657374732f77726f6e675f636f6d70696c65722f726573696475616c5f666974732e636f6e3a343a31342028736974652032290a")

/-! Round 2: witnesses for shapes no accepted source row had then (`row_coverage.lean`). Since round
12 the registered rows `source_exit_200` and `source_twelve_site_last_trap` have two of them: an exit
status in 128..254 and a trap at slot 2 or later. -/

/-- An exit status in 128..254, given by a literal no row uses (C1's plant). -/
def lit177 : Witness :=
  .cli "lit177" "fn main() -> u8 { return 177; }\n" "lcb exit 177 stderr 0; llvm exit 177 stderr 0"

/-- `literal + local`, which no accepted source row has. -/
def litPlusLocal : Witness :=
  .cli "lit_plus_local" "fn main() -> u8 {\n    let a: u8 = 7;\n    return 1 + a;\n}\n"
    "lcb exit 8 stderr 0; llvm exit 8 stderr 0"

/-- A binder name with a digit, which no accepted source row has. -/
def digitBinder : Witness :=
  .cli "digit_binder" "fn main() -> u8 {\n    let x1: u8 = 5;\n    return x1;\n}\n"
    "lcb exit 5 stderr 0; llvm exit 5 stderr 0"

/-- A trap at slot 2 on the unchecked route. -/
def trapSlot2 : Witness :=
  .row "trap_slot2" "fn main() -> u8 {\n    let a: u8 = 1 + 1;\n    let b: u8 = a + 1;\n    return b + 254;\n}\n"
    ("trap arithmeticOverflow 2 " ++
      "636f6e63726574653a20747261703a206f766572666c6f772061742074657374732f77726f6e675f636f6d70696c65722f747261705f736c6f74322e636f6e3a343a31342028736974652032290a")

/-- `local + itself`, a residual addition on the unchecked route; no accepted source row has it.
A trap row runs the unchecked route, where every addition is residual; an exit row's additions
are discharged and never reach the residual path. The local is bound to an addition: a local bound
to a literal reaches the SSA producer as that literal. -/
def selfAdd : Witness :=
  .row "self_add" "fn main() -> u8 {\n    let a: u8 = 50 + 100;\n    return a + a;\n}\n"
    ("trap arithmeticOverflow 1 " ++
      "636f6e63726574653a20747261703a206f766572666c6f772061742074657374732f77726f6e675f636f6d70696c65722f73656c665f6164642e636f6e3a333a31342028736974652031290a")

/-- Round 3: the residual-trap source through `concrete build`. The checked route refuses it
statically; the unchecked route would build it and trap, so the observation tells the routes
apart. -/
def checkedOverflow : Witness :=
  .cli "checked_overflow" "fn main() -> u8 {\n    let a: u8 = 200;\n    return a + 100;\n}\n"
    "refused 1: CORE-CHECK: checker refusal: addition at 3:14 (byte 52) is not proved to fit u8 [rule ConcreteSpec.Core.Slice0Rules.AdditionFits@1, tests/wrong_compiler/checked_overflow.con:3:14, bytes 52..53]"

/-- 120 additions in one expression, more SSA work than any CLI witness above and fewer values
than the LCB value limit `source_lcb_value_limit` reaches. -/
def manyAdds : Witness :=
  .cli "many_adds" ("fn main() -> u8 { return 42" ++ String.join (List.replicate 120 " + 0") ++ "; }\n")
    "lcb exit 42 stderr 0; llvm exit 42 stderr 0"

/-! ## The catalogue -/

def lex := "Concrete/Lex.lean"
/-- The scanner that runs: each lexer mutant changes the definition and this equal form of it. -/
def lexWork := "Concrete/LexWork.lean"
def lowerMIR := "Concrete/Core/LowerMIR.lean"
def ssaLowering := "Concrete/Memory/ReferenceSSALowering.lean"
def referenceSSA := "Concrete/Memory/ReferenceSSA.lean"
def birBuild := "Concrete/BIR/Build.lean"
def emitLCB := "Concrete/Backend/EmitLCB.lean"
def wordLemmas := "Concrete/Backend/LCBWordLemmas.lean"
def emitLLVM := "Concrete/Backend/EmitLLVM.lean"
def runtime := "Concrete/Backend/Runtime.lean"
def amd64 := ".lake/packages/lean-compiler-backend/LeanCompilerBackend/AMD64.lean"
def aarch64 := ".lake/packages/lean-compiler-backend/LeanCompilerBackend/AArch64.lean"
def typedA64 := ".lake/packages/lean-compiler-backend/LeanCompilerBackend/Verified/TypedA64.lean"

/-! Patches shared by a mutant and a combination of mutants. -/

def nativeRunner := "Concrete/Native/Runner.lean"
def nativeBuild := "Concrete/Native/Build.lean"

/-- P4: the comparison of a native build with its pinned replay is deleted. -/
def replayComparisonDropped : Patch :=
  ⟨nativeBuild, "      unless build.trace.records.map (·.outputs) == again.trace.records.map (·.outputs) do\n        throw (.toolFailure s!\"{build.backend} native build differs from its pinned replay\")\n", ""⟩

/-- The replay-difference plant, at the replay run of `buildSelection` itself: after the replay
runs, one zero byte is appended to each linked executable (`*.exe`) it wrote and to the bytes its
trace records for that file, and the altered trace is accepted again (`check`). The replay's
retained files still match its own trace, and trace acceptance does not pin a linker's output
bytes, so only the comparison of the build with its replay can see it. The original run is not
touched, whatever the paths. (Round 2 planted this in `readOutput` for any stage path containing
`replay`, which a checkout path could match; an in-process runtime-lowering plant is refused
earlier, by trace acceptance.) -/
def replayDiffers : Patch :=
  ⟨nativeBuild, "    let replayed ← runAccepted p replay (← liftExcept (selectionPlans selection p replay)) ops\n",
    "    let replayed ← runAccepted p replay (← liftExcept (selectionPlans selection p replay)) ops\n" ++
    "    let replayed ← replayed.mapM fun build => do\n" ++
    "      let records ← build.trace.records.mapM fun r => do\n" ++
    "        let outputs ← (r.step.outputs.zip r.outputs).mapM fun (path, bytes) => do\n" ++
    "          if path.toString.endsWith \".exe\" then\n" ++
    "            toolIO \"plant\" (IO.FS.writeBinFile (replay / path) (bytes.push 0))\n" ++
    "            pure (bytes.push 0)\n" ++
    "          else pure bytes\n" ++
    "        pure { r with outputs }\n" ++
    "      let trace : Trace := ⟨records⟩\n" ++
    "      match accepted : check build.plan trace with\n" ++
    "      | .ok () => pure (⟨build.backend, build.plan, trace, accepted⟩ : AcceptedBuild)\n" ++
    "      | .error _ => throw (.toolFailure \"plant: the altered replay trace is not accepted\")\n"⟩

def mutants : List Mutant := [
  { id := "pristine", stage := "control", intent := "no change: every step must pass"
    patches := [], witnesses := [lit255, leadingZero, unreachable, chain, lets,
      residualTrap, residualFits, lit177, litPlusLocal, digitBinder, trapSlot2, selfAdd, manyAdds,
      checkedOverflow]
    expected := "nothing (positive control)"
    control := some { verdict := "control ok", evidence := none } },
  -- Front end
  { id := "F1-lit-255-as-254", stage := "front end", intent := "the literal 255 is scanned as 254"
    patches := [⟨lex, "          positionalValue radix digits, typeSuffix, suffixOut.2⟩)", "          (if positionalValue radix digits = 255 then 254 else positionalValue radix digits), typeSuffix, suffixOut.2⟩)"⟩,
      ⟨lexWork, "        return .ok (some ⟨lexeme, value, typeSuffix, suffixOut.2⟩)",
        "        return .ok (some ⟨lexeme, if value = 255 then 254 else value, typeSuffix, suffixOut.2⟩)"⟩]
    witnesses := [lit255]
    expected := "Lex.lex_correct / registered_refines (Lexes); the legal_binder_trap row" },
  { id := "F2-leading-zero-accepted", stage := "front end", intent := "the decimal leading-zero refusal is dropped"
    patches := [⟨lex, "    if DigitsAccepted radix digits then\n      match decodeSuffix suffixOut.1 with", "    if True then\n      match decodeSuffix suffixOut.1 with"⟩,
      ⟨lexWork, "    if DigitsAccepted radix digits then\n      match ← decodeSuffixWork", "    if True then\n      match ← decodeSuffixWork"⟩]
    witnesses := [leadingZero]
    expected := "Lex.lex_correct (Lexes needs DigitsAccepted); Lex.lean's leading-zero examples" },
  { id := "F3-unreachable-accepted", stage := "front end", intent := "the unreachable-statement refusal (STMT-14) is dropped"
    patches := [⟨"ConcreteSpec/StageInterface.lean", "  | .ret value span :: rest => do\n    let (rhs, s) ← expr scope s value\n    let (ret, s) := rhs.asAtom s\n    if let next :: _ := rest then\n      throw (.surface (.unreachable next.span))\n", "  | .ret value span :: _ => do\n    let (rhs, s) ← expr scope s value\n    let (ret, s) := rhs.asAtom s\n"⟩]
    witnesses := [unreachable]
    expected := "the seal; the source_after_return row" },
  { id := "F4-checked-add-wraps", stage := "front end / lowering", intent := "every addition is marked statically discharged, so checked + wraps"
    patches := [⟨lowerMIR, "  | _ => ⟨0, .overflow, .residual⟩", "  | _ => ⟨0, .overflow, .discharged⟩"⟩]
    witnesses := [residualTrap]
    expected := "Core→MIR lowering soundness (discharge must be justified); trap rows" },
  { id := "F5-overflow-trap-dropped", stage := "SSA", intent := "the overflow guard branches to the continuation on both arms"
    patches := [⟨ssaLowering, "          .branch (.value sFlag) ⟨trapId, []⟩ ⟨contId, cont.arguments⟩", "          .branch (.value sFlag) ⟨contId, cont.arguments⟩ ⟨contId, cont.arguments⟩"⟩]
    witnesses := [residualTrap]
    expected := "the SSA renaming validator (run-time refusal); ssaRenaming_refines" },
  -- Lowering
  { id := "L1-let-order-swapped", stage := "lowering", intent := "a binding's instructions are placed after the rest of the block"
    patches := [⟨lowerMIR, "    pure ⟨head.locals ++ tail.locals, head.insts ++ tail.insts, head.boundary ++ tail.boundary⟩", "    pure ⟨head.locals ++ tail.locals, tail.insts ++ head.insts, head.boundary ++ tail.boundary⟩"⟩]
    witnesses := [lets]
    expected := "Core→MIR lowering soundness; Memory validation" },
  { id := "L2-flag-reuses-result-register", stage := "SSA", intent := "the overflow flag is allocated the result's register"
    patches := [⟨ssaLowering, "        let sFlag : SSAValue EarlyTy (.scalar .bool) := ⟨nr2 + 1⟩", "        let sFlag : SSAValue EarlyTy (.scalar .bool) := ⟨nr2⟩"⟩]
    witnesses := [residualTrap, residualFits]
    expected := "SSA.checkHandoff (fresh definitions); the renaming validator" },
  { id := "L3-return-wrong-binding", stage := "lowering", intent := "the return reads the previously numbered local"
    patches := [⟨lowerMIR, "  | .ret a _ => (.ret (some ⟨byteTy, lowerAtom a⟩), [p.endingOrigin.2])", "  | .ret a _ => (.ret (some ⟨byteTy, lowerAtom (match a with | .var x => .var ⟨x.id - 1⟩ | other => other)⟩), [p.endingOrigin.2])"⟩]
    witnesses := [chain]
    expected := "Core→MIR lowering soundness" },
  { id := "L4-discharge-misindexed", stage := "lowering", intent := "a binding looks up the next site's discharge"
    -- Both addition forms of `lowerBinding` (a slice-0 binding and a typed one). Shifting `pos`
    -- in the caller instead would also renumber the fresh place of a `_` binder.
    patches := [
      ⟨lowerMIR, "(.cons (lowerAtom l) (.cons (lowerAtom r) .nil)) [addCheck discharges ⟨pos⟩] []⟩],\n      []⟩\n  | .bind binder .u8 (.scalar (.atom a)) =>",
        "(.cons (lowerAtom l) (.cons (lowerAtom r) .nil)) [addCheck discharges ⟨pos + 1⟩] []⟩],\n      []⟩\n  | .bind binder .u8 (.scalar (.atom a)) =>"⟩,
      ⟨lowerMIR, "(.cons (lowerAtom l) (.cons (lowerAtom r) .nil)) [addCheck discharges ⟨pos⟩] []⟩],\n      []⟩\n  | .bind (.name x) (.nominal name) (.move y) =>",
        "(.cons (lowerAtom l) (.cons (lowerAtom r) .nil)) [addCheck discharges ⟨pos + 1⟩] []⟩],\n      []⟩\n  | .bind (.name x) (.nominal name) (.move y) =>"⟩]
    witnesses := [lets]
    expected := "Core→MIR lowering soundness; the emitter's no-trap-site check on admitted sources" },
  { id := "L5-literal-off-by-one", stage := "lowering", intent := "a u8 literal is encoded one too high"
    patches := [⟨lowerMIR, "  | .lit n => .literal ⟨encodeU8Literal n⟩", "  | .lit n => .literal ⟨encodeU8Literal (n + 1)⟩"⟩]
    witnesses := [chain]
    expected := "Core→MIR lowering soundness" },
  -- SSA and BIR
  { id := "S1-add-operands-swapped", stage := "SSA", intent := "the residual add's operands are swapped (commutative: may be equivalent)"
    patches := [⟨ssaLowering, "          .located mOrigin (.addWithOverflow t (.reg sDst) (.reg sFlag) sLhs sRhs)", "          .located mOrigin (.addWithOverflow t (.reg sDst) (.reg sFlag) sRhs sLhs)"⟩]
    witnesses := [residualTrap, residualFits]
    expected := "the renaming validator (operand order) or nothing if equivalent" },
  { id := "S2-op-dropped", stage := "SSA", intent := "an ordinary operation (a discharged add) is dropped"
    patches := [⟨ssaLowering, "        return ⟨loads ++ op :: seg.body, seg.ending, seg.boundaryOrigins,", "        return ⟨loads ++ (op :: seg.body).tail, seg.ending, seg.boundaryOrigins,"⟩]
    witnesses := [chain]
    expected := "SSA.checkHandoff / the renaming validator" },
  { id := "S3-bir-branch-swapped", stage := "BIR", intent := "BIR formation swaps the two arms of every branch"
    patches := [⟨birBuild, "  | .branch test yes no => .ok (.branch test yes no, sites)", "  | .branch test yes no => .ok (.branch test no yes, sites)"⟩]
    witnesses := [residualTrap, residualFits]
    expected := "BIR.Build.build_registered_sound" },
  { id := "S4-bir-instruction-dropped", stage := "BIR", intent := "BIR formation drops each block's last instruction"
    patches := [⟨birBuild, "        (acc.push ⟨block.id, block.params, block.body, ending, block.boundaryOrigins⟩) sites'", "        (acc.push ⟨block.id, block.params, block.body.dropLast, ending, block.boundaryOrigins⟩) sites'"⟩]
    witnesses := [chain]
    expected := "BIR.Build.build_registered_sound" },
  { id := "S5-bir-trap-index-off", stage := "BIR", intent := "a trap names the slot after its table entry"
    patches := [⟨birBuild, "  | .trap kind origin => .ok (.trap ⟨sites.size⟩, sites.push ⟨kind, origin⟩)", "  | .trap kind origin => .ok (.trap ⟨sites.size + 1⟩, sites.push ⟨kind, origin⟩)"⟩]
    witnesses := [residualTrap]
    expected := "BIR.Build.build_registered_sound; trap rows" },
  { id := "S6-ssa-handoff-check-skipped", stage := "evidence", intent := "the SSA handoff validator is not run"
    patches := [⟨referenceSSA, "  unless Concrete.SSA.checkHandoff (language := EarlyLang slice) ssa do\n    throw (.validationFailed ⟨``SSA.WF, 1⟩ .program)\n", ""⟩]
    witnesses := [chain]
    expected := "ReferenceSSA.buildSSA_validated / buildSSA_sound" },
  { id := "S7-renaming-check-skipped", stage := "evidence", intent := "the SSA renaming validator is not run"
    -- Since #339 the check also returns the SSA work it left; skipping it hands on the whole
    -- budget, as if the renaming check had cost nothing.
    patches := [⟨referenceSSA, "  let checked ← (SSARenamingCheck.checkProducerRenaming memory ssa rfl).mapError\n    (fun failure => failure.toStageFailure profile)\n  return (ssa, checked.2)", "  return (ssa, profile.maxSSAWork)"⟩]
    witnesses := [chain]
    expected := "ReferenceSSA.buildSSA_validated (ssaRenaming_refines needs the check)" },
  -- LCB, LLVM and the native path
  { id := "N1-lcb-trap-word-off", stage := "LCB", intent := "the LCB body returns the trap word of the next slot"
    patches := [⟨emitLCB, "  | .trap slot => .ok (.ret (.literal (trapWord slot.index)))", "  | .trap slot => .ok (.ret (.literal (trapWord (slot.index + 1))))"⟩]
    witnesses := [residualTrap]
    expected := "LCB adapter correctness (emit_correct); trap rows" },
  { id := "N2-runtime-trap-status-133", stage := "runtime", intent := "the LCB runtime exits 133 instead of 134 on a trap"
    patches := [⟨runtime, "    \"    call $_exit(w 134)\\n    ret 0\\n\"", "    \"    call $_exit(w 133)\\n    ret 0\\n\""⟩]
    witnesses := [residualTrap]
    expected := "the seal; trap rows (the runtime is premise P_lcb_runtime_lowering / P_rt)" },
  { id := "N3-trap-message-changed", stage := "LCB", intent := "the emitted runtime's trap line says overfluw"
    patches := [⟨emitLCB, "    let some diagnostics := bir.sites.toList.mapM (·.diagnosticLine bir.project)", "    let some diagnostics := bir.sites.toList.mapM (fun site => (site.diagnosticLine bir.project).map (·.replace \"overflow\" \"overfluw\"))"⟩]
    witnesses := [residualTrap]
    expected := "the emit contract LCBInput.RuntimeMatches; trap rows" },
  { id := "N4-lcb-frame-8-short", stage := "native (LCB dependency)", intent := "the AMD64 prologue reserves 8 bytes less than the frame"
    patches := [⟨amd64, "  if frame != 0 then lines := lines ++ [s!\"\\tsubq ${frame}, %rsp\"]", "  if frame != 0 then lines := lines ++ [s!\"\\tsubq ${frame - 8}, %rsp\"]"⟩]
    witnesses := [chain, lets]
    expected := "nothing proved (P_lcb_compatibility); the frame check of the published x86-64 assembly (native_trace_check.lean, in the dual-route harness)" },
  { id := "N5-runtime-trap-write-dropped", stage := "runtime", intent := "the LCB runtime exits 134 without writing the trap line"
    patches := [⟨runtime, "    s!\"@t{i}\\n    call $concrete_rt_write_all(l $site{i}, l {message.utf8ByteSize})\\n\" ++", "    s!\"@t{i}\\n    # {message.utf8ByteSize}\\n\" ++"⟩]
    witnesses := [residualTrap]
    expected := "the seal; trap rows (P_lcb_runtime_lowering / P_trap_site)" },
  { id := "N6-lcb-overflow-bound-off", stage := "LCB", intent := "the adapter's overflow compare is against 2^bits + 1"
    patches := [⟨wordLemmas, "  [wordIns (n + 4) (.compare .unsignedLT .word (.local (n + 1)) (.literal (word (2 ^ t.bits)))),", "  [wordIns (n + 4) (.compare .unsignedLT .word (.local (n + 1)) (.literal (word (2 ^ t.bits + 1)))),"⟩]
    witnesses := [residualTrap]
    expected := "LCB adapter correctness (flag_word); the legal_binder_trap row" },
  { id := "N7-runtime-exit-threshold-255", stage := "runtime", intent := "the LCB runtime treats 255 as a trap word"
    patches := [⟨runtime, "%ok =w cultw %w, 256", "%ok =w cultw %w, 255"⟩]
    witnesses := [lit255]
    expected := "the seal; the boundary rows" },
  { id := "V1-llvm-return-sext", stage := "LLVM", intent := "the LLVM component sign-extends a u8 return word"
    patches := [⟨emitLLVM, "      return [.instruction (.convert (.result j) .zext (.integer w, arg') (.integer .u32)),", "      return [.instruction (.convert (.result j) .sext (.integer w, arg') (.integer .u32)),"⟩]
    witnesses := [lit255]
    expected := "nothing proved: LLVMDetermines's machine (LLVMMachine) gives every conversion the same meaning, so P_print covers the kind; the boundary rows" },
  { id := "V2-llvm-trap-word-off", stage := "LLVM", intent := "the LLVM component returns 257 + slot on a trap"
    patches := [⟨emitLLVM, "(Int.ofNat (256 + slot.index))", "(Int.ofNat (257 + slot.index))"⟩]
    witnesses := [residualTrap]
    expected := "the build stops in the private lemma LLVMDetermines.follow_result (since #374; its private Shows reads a trap's slot as word - 256), a proof-script stop: the public behaviors_of_bytes is determinacy (equal emitted bytes, same behaviors) and 257 + slot is still one word per slot, so whether its statement excludes V2 is open; trap rows" },
  -- Publication
  { id := "P1-launcher-gets-component", stage := "publication", intent := "the LLVM plan writes the component module as launcher.ll"
    patches := [⟨"Concrete/Native/Plan.lean", "    roots := [(\"component.ll\", output.bytesAt .component), (\"launcher.ll\", output.bytesAt .launcher)]\n    steps := llvmSteps p cwd", "    roots := [(\"component.ll\", output.bytesAt .component), (\"launcher.ll\", output.bytesAt .component)]\n    steps := llvmSteps p cwd"⟩]
    witnesses := [chain]
    expected := "the plan's pinned equation; LLVM rows (link failure)" },
  -- Round 3: `Trace.inventory` alone. `Trace.files`, which `verifyRetained` also reads, is
  -- unchanged (round 2 patched `Trace.files`, so its kill came from the mutated check itself).
  { id := "P2-inventory-digests-inputs", stage := "publication", intent := "the published sha256 inventory hashes each job's inputs under its output names"
    patches := [⟨nativeRunner, "  String.join ((trace.files plan).map fun (path, bytes) => inventoryLine (hex bytes) path.toString)",
      "  String.join ((plan.roots ++ trace.records.flatMap fun r => r.step.outputs.zip r.inputs).map fun (path, bytes) => inventoryLine (hex bytes) path.toString)"⟩]
    witnesses := [chain]
    expected := "Trace.inventory_lines" },
  { id := "P3-inventory-validation-or", stage := "publication", intent := "stage inventory validation uses || instead of &&"
    patches := [⟨"Concrete/Native/Publication.lean", "actual.all (·.regular) &&\n    expected.mergeSort == (actual.map (·.name)).mergeSort", "actual.all (·.regular) ||\n    expected.mergeSort == (actual.map (·.name)).mergeSort"⟩]
    witnesses := [chain]
    expected := "Publication.validate_inventory" },
  { id := "P4-replay-comparison-dropped", stage := "publication", intent := "the native build is no longer compared with its pinned replay"
    patches := [replayComparisonDropped]
    witnesses := [chain]
    expected := "nothing proved; the replay control (replay_control.lean)" },
  -- Evidence path
  { id := "E1-link-inputs-premise-dropped", stage := "evidence", intent := "P_link_inputs is dropped from the LCB-path premises"
    patches := [⟨"Concrete/Chain/Native.lean", "  Contracts.Refines n.objectOperands n.objects [build.bodyObject, build.runtimeObject]\n    build.linkInputs ∧\n", "  True ∧\n"⟩]
    witnesses := [chain]
    expected := "Slice0EndToEnd.registered_lcb_image (Chain.lcb_outputImage needs it)" },
  { id := "E2-cli-unchecked-route-key", stage := "evidence", intent := "concrete build selects its claim with the unchecked route key"
    patches := [⟨"Concrete/Driver/Build.lean", "    ⟨ConcreteSpec.StageInterface.slice0, b, .checked⟩", "    ⟨ConcreteSpec.StageInterface.slice0, b, .unchecked⟩"⟩]
    witnesses := [chain, checkedOverflow]
    expected := "nothing: it changes neither phase the CLI runs (ConcreteChecks/WrongCompilerGaps.lean, cliRouteKey_inert); checked_overflow would build and trap on the unchecked route" },
  -- Round 2. Controls first: the runner must report a planted survivor as one, and the replay
  -- comparison must refuse a planted replay difference.
  -- C1 plants its fault where only a premise speaks. Since #374 the LLVM emitter is not such a place:
  -- Since #374 a literal the LLVM emitter decodes wrongly stops the build in the private lemma
  -- `LLVMDetermines.decodeLiteral_bits`, so the control plants in the text LCB prints for the body,
  -- at the printer each host's build runs (`hostPatches`): x86_64-linux and aarch64-linux go through
  -- the compatibility path (`ImageTheorem.lcbPath`, `EmitLCB.assembleFunction`), printed by
  -- `AMD64.emitModuleValidated` and `AArch64.emitModuleValidated`; aarch64-macos goes through LCB's
  -- verified path, whose instructions `Verified.TypedA64` renders (private `renderInstruction`). Each
  -- text is a premise (P_lcb_compatibility, P_lcb_native), and no theorem reads the printed constant.
  { id := "C1-planted-survivor", stage := "control", intent := "planted: the text LCB prints for the body loads the constant 177 as 178"
    patches := []
    hostPatches := [
      ("x86_64-linux", [⟨amd64, "  | .constant n => pure [s!\"\\tmov{if w == .long then \"absq\" else \"l\"} ${Semantics.constant w n}, {reg w r}\"]",
        "  | .constant n => pure [s!\"\\tmov{if w == .long then \"absq\" else \"l\"} ${Semantics.constant w (if n = 177 then 178 else n)}, {reg w r}\"]"⟩]),
      ("aarch64-linux", [⟨aarch64, "  | .constant n => return if slots.registers.isEmpty then immediate width destination n\n    else compactImmediate width destination n",
        "  | .constant n => return if slots.registers.isEmpty then immediate width destination (if n = 177 then 178 else n)\n    else compactImmediate width destination (if n = 177 then 178 else n)"⟩]),
      ("aarch64-macos", [⟨typedA64, "  | .movz width reg chunk shift => s!\"\\tmovz {register width reg}, #{chunk}, lsl #{shift}\"",
        "  | .movz width reg chunk shift => s!\"\\tmovz {register width reg}, #{if chunk == 177 && shift == 0 then 178 else chunk}, lsl #{shift}\""⟩])]
    witnesses := [lit177]
    expected := "nothing on any host; must be SURVIVOR. x86_64-linux: LCB's AMD64 printer (premise P_lcb_compatibility); no checker reads an x86-64 image's words. aarch64-linux: LCB's AArch64 printer (P_lcb_compatibility); the final-image checker refuses lit177's certificate (CertificateFile.issue: the certificate's observation is not the source's), so the build publishes lcb.cert-refused and lcb.image-receipt-refused instead of lcb.cert and lcb.image-receipt, exits 0 and publishes the image, and no theorem, fixture, row or runner step reads those notes. aarch64-macos: the verified path's text, the private TypedA64.renderInstruction (P_lcb_native), which no theorem unfolds at movz; no image checker on that host. That renderer prints one instruction at a time, so there the plant changes every constant whose low halfword is 177 (a movz at shift 0), not 177 alone. No seal file pins LCB, and no row or fixture loads 177"
    control := some { verdict := "SURVIVOR", evidence := some ("lit177", .observed "lcb exit 178") } },
  { id := "C2-replay-differs", stage := "control", intent := "planted: the replay's linked executables get one extra byte"
    patches := [replayDiffers]
    witnesses := [chain]
    expected := "the replay comparison (Native/Build.lean buildSelection) refuses every build, the registered rows' public CLI builds included"
    control := some { verdict := "REFUSES A VALID PROGRAM",
                      evidence := some ("chain", .replayRefused),
                      rows := .stoppedBy "replay-differs" } },
  -- LLVM emitter, aimed at shapes the rows miss. Since #374 `Backend.LLVMDetermines` covers its items.
  { id := "V3-llvm-overflow-signed", stage := "LLVM", intent := "an unsigned residual add calls the signed overflow intrinsic"
    patches := [⟨emitLLVM, "pair (.overflow .add t) [(i, lhs'), (i, rhs')]",
        "pair (.overflow .add (match t with | .u8 => .i8 | .u16 => .i16 | .u32 => .i32 | .u64 => .i64 | t => t)) [(i, lhs'), (i, rhs')]"⟩,
      ⟨emitLLVM, ".declare (.overflowPair w) (.overflow .add t) [.integer w, .integer w]",
        ".declare (.overflowPair w) (.overflow .add (match t with | .u8 => .i8 | .u16 => .i16 | .u32 => .i32 | .u64 => .i64 | t => t)) [.integer w, .integer w]"⟩]
    witnesses := [residualTrap, residualFits, selfAdd]
    expected := "the build stops in the private lemma EmitLLVM.intrinsicDeclarations_globals (the intrinsic declarations; measured since round 13); unsigned trap rows" },
  { id := "V4-llvm-edge-split-dropped", stage := "LLVM", intent := "a branch to the same parameterized block on both arms is not split"
    patches := [⟨emitLLVM, "      let noIdx := match splits.find? (·.predIndex == j) with\n        | some sp => sp.splitIndex\n        | none => rawNoIdx\n",
      "      let noIdx := (splits.find? (·.predIndex == j)).elim rawNoIdx fun _ => rawNoIdx\n"⟩]
    witnesses := [chain, residualTrap, trapSlot2]
    expected := "the build stops in the private lemma LLVMDetermines.follow_branch (since #374, for every BIR, whatever its shape), a proof-script stop: whether the public behaviors_of_bytes (determinacy) excludes V4 is open; no slice 0 program has the shape (Interfaces.SSAGraph.BlockGuardsAddWithOverflow: the guard's arms go to different blocks), so no row or witness changes" },
  { id := "V5-llvm-literal-left-refused", stage := "LLVM", intent := "the LLVM component refuses an arithmetic operation whose left operand is a literal"
    patches := [⟨emitLLVM, "                | .nil => do\n                  let lhs' ← emitRead language lhs\n",
      "                | .nil => do\n                  if let .literal _ := lhs then throw (.invalidInput invalidInputRule)\n                  let lhs' ← emitRead language lhs\n"⟩]
    witnesses := [litPlusLocal, chain]
    expected := "EmitLLVM.emitBIR_ok_of_wf (acceptance of well-formed BIR); otherwise rows with literal + literal" },
  { id := "V6-llvm-trap-word-saturates", stage := "LLVM", intent := "the LLVM component's trap word saturates at slot 1"
    patches := [⟨emitLLVM, "(Int.ofNat (256 + slot.index))", "(Int.ofNat (256 + min slot.index 1))"⟩]
    witnesses := [trapSlot2]
    expected := "the build stops in the private lemma LLVMDetermines.follow_result (since #374), a proof-script stop: whether the public behaviors_of_bytes (determinacy) excludes V6 is open; the source_twelve_site_last_trap row" },
  -- Publication: the replay comparison and the retained-file check, alone and combined.
  { id := "P5-replay-dropped-and-differs", stage := "publication", intent := "P4 and the planted replay difference together"
    patches := [replayComparisonDropped, replayDiffers]
    witnesses := [chain]
    expected := "the replay control (replay_control.lean); the published bytes are right, the replay's are discarded" },
  { id := "P6-retained-check-dropped", stage := "publication", intent := "both verifyRetained calls (the replay's and the build's) are removed"
    patches := [⟨nativeBuild, "    verifyRetained replay replayed\n", ""⟩, ⟨nativeBuild, "  verifyRetained stage built\n", ""⟩]
    witnesses := [chain]
    expected := "the replay control (replay_control.lean), whose linker changes a retained file; on the pinned tools, which change none, the builds are the same" },
  -- Refusing valid programs: the theorems are about accepted runs only.
  -- Round 3: the production scanner itself, its definition and the loop that runs (round 2 patched `identContinue?`, which only the
  -- lemma `identContinue?_iff` and an example read). `scanIdentBody` also scans every keyword and
  -- type name, so `u8` splits as well and every program is refused.
  { id := "R1-ident-digit-refused", stage := "front end", intent := "the identifier scanner stops an identifier body at a digit"
    patches := [⟨lex, "    if IdentContinue c then let (body, rest) := scanIdentBody cs; (c :: body, rest)",
      "    if IdentContinue c ∧ ¬(48 ≤ c ∧ c ≤ 57) then let (body, rest) := scanIdentBody cs; (c :: body, rest)"⟩,
      ⟨lexWork, "    if IdentContinue c then return .inr", "    if IdentContinue c ∧ ¬(48 ≤ c ∧ c ≤ 57) then return .inr"⟩]
    witnesses := [digitBinder]
    expected := "Lex.scanIdentBody_sound / scanIdentBody_complete / identifier_complete (per-token soundness and completeness; lex_correct is soundness only)" },
  { id := "R2-ssa-self-add-refused", stage := "SSA", intent := "the SSA producer refuses a residual add of a value to itself"
    patches := [⟨ssaLowering, "        let (rhsLoads, sRhs, nr2) ← lowerRead (operandSite 1) afterLhs mRhs nr1\n",
      "        let (rhsLoads, sRhs, nr2) ← lowerRead (operandSite 1) afterLhs mRhs nr1\n        if (match sLhs, sRhs with | .value a, .value b => a.id == b.id | _, _ => false) then throw invalidMemoryRule\n"⟩]
    witnesses := [selfAdd, residualTrap]
    expected := "nothing proved (no acceptance theorem); no row adds a local to itself" },
  { id := "R3-ssa-budget-cut", stage := "driver", intent := "the default SSA work budget loses two zeros"
    patches := [⟨"Concrete/Driver/Registry.lean", "def productionSSAWork : Nat := 64000000", "def productionSSAWork : Nat := 640000"⟩]
    witnesses := [chain, lets, manyAdds]
    expected := "fixtures pinning the default; the lcb_value_limit row if its work exceeds the cut" }
]

/-! ## Processes and files -/

/-- How a step ended. A bounded step's outcome is the one `scripts/checks/lib/bounded_exec.py`
(the gates' watchdog) writes to its status file, never to the step's streams, so nothing the step
prints can fake or hide it. -/
inductive Outcome where
  /-- The step ended by itself with this status (128+S for a signal S it raised itself, the
  watchdog's `signal S`). -/
  | exited (code : UInt32)
  | timedOut
  /-- The watchdog wrote no outcome: it failed or was cancelled. -/
  | lost
  /-- The step's end was not its own (the watchdog's `interrupted S`, a signal it did not send, or
  `loader N`, a status 126 or 127 its loader or interpreter may have written): `why`. -/
  | interrupted (why : String)
  deriving BEq

structure Run where
  outcome : Outcome
  out : String

/-- The exit status, when the step finished. -/
def Run.code (r : Run) : Option UInt32 :=
  match r.outcome with
  | .exited code => some code
  | _ => none

/-- The step did not finish within its bound, its watchdog lost it, or it was interrupted. -/
def Run.incomplete (r : Run) : Bool := r.code.isNone

/-- A decimal number as the watchdog writes it: digits, no leading zero. -/
def decimal (n : String) : Option Nat :=
  n.toNat?.bind fun k => if toString k == n then some k else none

/-- The `LEAN_NUM_THREADS` of every step: the caller's when it is 1 to 4, else 4, the gates' bound
(`scripts/checks/lib/limits.sh`). -/
def leanThreads : IO String :=
  return (← IO.getEnv "LEAN_NUM_THREADS").filter (["1", "2", "3", "4"].contains ·) |>.getD "4"

/-- An unbounded shell step (git and file bookkeeping). -/
def sh (cwd : FilePath) (script : String) (env : Array (String × Option String) := #[]) : IO Run := do
  let o ← IO.Process.output {
    cmd := "bash", args := #["-c", script ++ " 2>&1"], cwd := some cwd,
    env := #[("LEAN_NUM_THREADS", some (← leanThreads))] ++ env }
  return ⟨.exited o.exitCode, o.stdout ++ o.stderr⟩

def quote (s : String) : String := "'" ++ s.replace "'" "'\\''" ++ "'"

/-- `script` in `cwd` under the gates' watchdog, from the checkout running this file (a mutant
never changes it): `secs` seconds, then SIGTERM to its process group and SIGKILL `grace` seconds
later. The watchdog's status file lies next to `cwd`, outside the worktree. -/
def bounded (base cwd : FilePath) (secs grace : Nat) (script : String)
    (env : Array (String × Option String) := #[]) : IO Run := do
  let status : FilePath := cwd.toString ++ ".status"
  if ← status.pathExists then IO.FS.removeFile status
  let watchdog := base / "scripts/checks/lib/bounded_exec.py"
  let r ← sh cwd (s!"python3 -I {quote watchdog.toString} --timeout {secs} --kill-after {grace} " ++
    s!"--status {quote status.toString} -- bash -c {quote ("{ " ++ script ++ "\n} 2>&1")}") env
  let outcome ← if ← status.pathExists then
      let text := (← IO.FS.readFile status).trimAscii.toString
      pure <| match text.splitOn " " with
        | ["exit", n] => match decimal n with
          | some k => if k < 256 then .exited k.toUInt32 else .lost
          | none => .lost
        | ["signal", n] => match decimal n with
          | some k => if 0 < k && k < 128 then .exited (128 + k).toUInt32 else .lost
          | none => .lost
        | ["interrupted", n] | ["loader", n] => if (decimal n).isSome then .interrupted text else .lost
        | ["timeout"] => .timedOut
        | _ => .lost
    else pure .lost
  if ← status.pathExists then IO.FS.removeFile status
  return ⟨outcome, r.out⟩

/-- Wall-clock bounds, in seconds, for the seal, the library build, the registered rows and the
CLI build of one mutant. -/
def limits : Nat × Nat × Nat × Nat := (300, 2700, 2700, 1200)

/-- The theorem build's targets: the modules stating the theorems about every program (the registered
route's refinement `Slice0EndToEnd.registered_refines`, the CLI's `Driver.run_refines` and
`Driver.NoOverRefusal`, the native links of `Chain.NativeLinks`, the determinacy of a safe BIR's
behaviors by its emitted LLVM bytes `Backend.LLVMDetermines.behaviors_of_bytes`, the charged work of a refusal
`Driver.RefusalWork.refusal_work`, where a manifest refusal points `Driver.ManifestRefusals`, the
LCB body frame's soundness `Backend.StackBound.Slice0`, and the published roots `FinalRoots`), the
narrow emitter's `Concrete.Stages` and the CLI (`concrete`, root `Main`). The default targets add
the kernel-evaluated fixtures (`Concrete.Certificate`, `ConcreteChecks`), which pin outputs of
particular programs rather than prove a property of every program. The theorem build runs first
for every mutant; when it passes, the mutant goes on to the default build, the rows and the
witnesses even if the fixtures fail, so the verdict says whether anything beyond them stops it.
Every module the library root `Concrete` imports is in these targets' import closure or named in
`outsideTheoremBuild` (`theoremBuildProblems`, run by `--check`), so a module of theorems cannot
land outside the theorem build unnoticed. -/
def theoremModules : List String :=
  ["Concrete.Stages", "Concrete.Slice0EndToEnd", "Concrete.Driver.Refines", "Concrete.Driver.NoOverRefusal",
    "Concrete.Chain.NativeLinks", "Concrete.Backend.LLVMDetermines", "Concrete.Driver.RefusalWork",
    "Concrete.Driver.ManifestRefusals", "Concrete.Backend.StackBound.Slice0", "Concrete.FinalRoots"]

def theoremTargets : String := " ".intercalate (theoremModules ++ ["concrete"])

/-- The modules the library root `Concrete` imports outside the theorem build's import closure, each
with why: they prove nothing about the compiler's behavior on every program (controls and fixtures
that pin particular programs, helpers of the checks, modules on no path of the compiler). -/
def outsideTheoremBuild : List (String × String) := [
  ("Concrete.BIR.Evaluate", "the fixtures' and the emitter's executable BIR evaluator, an oracle"),
  ("Concrete.BIR.Text", "the emitter's BIR text, an oracle's input"),
  ("Concrete.CheckAnswer", "the answer channel of the check helpers"),
  ("Concrete.Driver.Reference", "the slice-1 reference driver of a check"),
  ("Concrete.IntegratedCore.Controls", "controls"),
  ("Concrete.LL1", "a compatibility import of the specification's LL(1) checker"),
  ("Concrete.Memory.AddressCeilingControl", "a control"),
  ("Concrete.Memory.AggregateLayoutControl", "a control"),
  ("Concrete.Memory.Controls", "controls"),
  ("Concrete.Memory.ExhaustionControl", "a control"),
  ("Concrete.Memory.TransferControl", "a control"),
  ("Concrete.Memory.TransferRollbackControl", "a control"),
  ("Concrete.Native.PublicationControl", "the publication control's barrier"),
  ("Concrete.NativeImage.Arm64Fidelity", "the ISA premise, stated in words"),
  ("Concrete.NativeImage.Census", "the opcode census of the fixture images"),
  ("Concrete.Origins", "location lemmas no compiler module imports"),
  ("Concrete.Profile", "a budget constant no compiler module imports"),
  ("Concrete.Validation.Lockstep", "a validation library no compiler module imports"),
  ("Concrete.Validation.Trie", "a validation library no compiler module imports")]

/-- The modules a Lean file's header imports, as Lean's own header parser reads them (`parseImports'`,
the route of `scripts/checks/lib/module_graph.lean`): comments around and between the imports are
Lean's to skip, and a header Lean cannot parse is an error, not a shorter list. `Init`, which Lean's
header imports implicitly, is the toolchain's, not this package's, and is left out. -/
def headerImports (text : String) (fileName : String) : IO (List String) := do
  let header ← Lean.parseImports' text fileName
  return (header.imports.toList.map (·.module.toString)).filter (· != "Init")

/-- Where `targets` (with `Main`, the CLI's root) and `outside` fail to partition the imports of the
library root `root`: a module in neither (it would build only in the default build, where an error
in its theorems reads as a fixture's), one in both, a listed one the root no longer imports, a
module listed twice, or a target with no file. `read m` is the text of module `m` when it is one of
this package's own; the closure follows those, and another package's modules end it. -/
partial def partitionProblems (targets outside : List String) (root : String)
    (read : String → IO (Option String)) : IO (List String) := do
  let rec close (todo seen : List String) : IO (List String) := do
    match todo with
    | [] => return seen
    | m :: rest =>
      if seen.contains m then close rest seen
      else match ← read m with
        | some text => close (rest ++ (← headerImports text m)) (seen ++ [m])
        | none => close rest seen
  let closure ← close (targets ++ ["Main"]) []
  let rootImports ← headerImports root "Concrete.lean"
  let mut problems := []
  for m in targets do
    if (← read m).isNone then problems := problems ++ [s!"{m}: a theorem target with no file"]
  for m in rootImports do
    match closure.contains m, outside.contains m with
    | false, false => problems := problems ++ [s!"{m}: imported by Concrete.lean, neither in the theorem build nor in outsideTheoremBuild"]
    | true, true => problems := problems ++ [s!"{m}: in the theorem build and in outsideTheoremBuild"]
    | _, _ => pure ()
  for m in outside do
    unless rootImports.contains m do problems := problems ++ [s!"{m}: in outsideTheoremBuild, not imported by Concrete.lean"]
  unless outside.eraseDups.length == outside.length do problems := problems ++ ["outsideTheoremBuild names a module twice"]
  return problems

/-- The text of this package's module `m` under `base`, if it has a file. -/
def moduleText (base : FilePath) (m : String) : IO (Option String) := do
  let f := base / (m.replace "." "/" ++ ".lean")
  if ← f.pathExists then return some (← IO.FS.readFile f) else return none

/-- `partitionProblems` of the checkout at `base`: the theorem build's targets and
`outsideTheoremBuild` against its `Concrete.lean`. -/
def theoremBuildProblems (base : FilePath) : IO (List String) := do
  partitionProblems theoremModules (outsideTheoremBuild.map (·.1))
    (← IO.FS.readFile (base / "Concrete.lean")) (moduleText base)

/-- The partition's negative control on the checkout at `base`: with
`Concrete.Driver.ManifestRefusals` taken out of the theorem build's targets and its import moved to
the end of the real `Concrete.lean` behind a trailing block comment, `partitionProblems` must
report it (and nothing else). -/
def rootPartitionControl (base : FilePath) : IO (Option String) := do
  let m := "Concrete.Driver.ManifestRefusals"
  let root ← IO.FS.readFile (base / "Concrete.lean")
  let kept := (root.splitOn "\n").filter (·.trimAscii.toString != s!"import {m}")
  unless kept.length + 1 == (root.splitOn "\n").length do
    return some s!"Concrete.lean does not import {m} on one line of its own"
  let moved := "\n".intercalate kept ++ s!"\nimport {m} /- diagnostics -/\n"
  let got ← partitionProblems (theoremModules.erase m) (outsideTheoremBuild.map (·.1)) moved (moduleText base)
  if got == [s!"{m}: imported by Concrete.lean, neither in the theorem build nor in outsideTheoremBuild"] then return none
  return some s!"with {m} out of the targets and its import commented, the partition reported {got}"

/-- The partition's negative controls, on an in-memory package: a root importing a target `T`
(which imports `H`), a listed `L`, and `N1`, `N2`, `N3` in neither, `N1` behind a trailing block
comment on its import, `N2` after that line, `N3` after a nested block comment between imports. Each of
`N1`, `N2`, `N3` must be reported, `H` (in the closure) and `L` (listed) must not; with `N1`,
`N2`, `N3` listed, nothing is reported; a header Lean cannot parse is an error. -/
def partitionControl : IO Unit := do
  let files : List (String × String) :=
    [("T", "import H\n"), ("H", ""), ("L", ""), ("N1", ""), ("N2", ""), ("N3", "")]
  let read (m : String) : IO (Option String) := return files.lookup m
  let root := "/- doc -/\nimport T\nimport L\nimport N1 /- note -/\nimport N2\n/- between\n  /- nested -/ -/\nimport N3 -- why\nimport H\n"
  let neither (m : String) := s!"{m}: imported by Concrete.lean, neither in the theorem build nor in outsideTheoremBuild"
  let got ← partitionProblems ["T"] ["L"] root read
  unless got == [neither "N1", neither "N2", neither "N3"] do
    throw (IO.userError s!"partition control: {got}")
  let got ← partitionProblems ["T"] ["L", "N1", "N2", "N3"] root read
  unless got.isEmpty do throw (IO.userError s!"partition control, all listed: {got}")
  let got ← partitionProblems ["T"] ["L", "N1", "N2", "N3", "H"] root read
  unless got == ["H: in the theorem build and in outsideTheoremBuild"] do
    throw (IO.userError s!"partition control, H in both: {got}")
  let got ← partitionProblems ["T", "Gone"] ["L", "N1", "N2", "N3", "Gone2"] root read
  unless got == ["Gone: a theorem target with no file", "Gone2: in outsideTheoremBuild, not imported by Concrete.lean"] do
    throw (IO.userError s!"partition control, missing files: {got}")
  match ← (partitionProblems ["T"] ["L"] "import T\nimport\n" read).toBaseIO with
  | .ok got => throw (IO.userError s!"partition control: an unparsable header read as {got}")
  | .error _ => pure ()

#eval partitionControl

def occurrences (text pattern : String) : Nat :=
  if pattern.isEmpty then 0 else (text.length - (text.replace pattern "").length) / pattern.length

def lines (s : String) : List String := s.splitOn "\n"

def tailLines (n : Nat) (s : String) : String :=
  let ls := (lines s).filter (!·.isEmpty)
  "\n".intercalate (ls.drop (ls.length - n))

def clip (n : Nat) (s : String) : String := if s.length ≤ n then s else (s.take n).toString ++ "…"

/-! ## One mutant in one scratch worktree -/

/-- A witness that changed: its name, its observation's text, and whether its own CLI build was
refused by the replay comparison (`CliClass.replayDiffers`, a structured class). -/
structure Observed where
  witness : String
  text : String
  replayRefused : Bool := false

structure Verdict where
  id : String
  sealCheck : String
  build : String
  failing : List String
  errors : List String
  rows : String
  witness : String
  verdict : String
  /-- The positive evidence of each check a kill names, as `measure` produces it from each check's
  own structured channel (`seal: answer 1`, `build: theorem NAME, …`, `fixtures: …`,
  `rows: differs ROW, check LABEL, …`; `signatureForm`), `-` for any other verdict. -/
  signature : String := "-"
  /-- Each witness that changed, with its own observation (a control's evidence, `controlled`). -/
  observed : List Observed := []

def witnessPath (name : String) : String := s!"tests/wrong_compiler/{name}.con"

/-- The manifest of the witness pass: `tests/manifest.tsv` with the mutant's witness rows inserted
right after the header line, so they run before any registered row can stop `tests.sh`. -/
def witnessManifest : String := "tests/manifest-wrong-compiler.tsv"

/-- The files of the checkout at `root` that the mutant changes on the host target `host`
(`Mutant.patchesOn`), with their mutated text, or the first patch whose site does not occur exactly
once (after the earlier patches) or changes nothing. -/
def patched (root : FilePath) (m : Mutant) (host : String) : IO (Except String (List (String × String))) := do
  let mut files : List (String × String) := []
  for p in m.patchesOn host do
    let text ← match files.lookup p.file with
      | some text => pure text
      | none => IO.FS.readFile (root / p.file)
    let n := occurrences text p.old
    if n != 1 || p.old == p.new then
      return .error s!"{n} sites of the mutation `{clip 60 p.old}` in {p.file}"
    files := (p.file, text.replace p.old p.new) :: files.filter (·.1 != p.file)
  return .ok files

/-- Apply the mutant's patches for the host target `host` to the worktree `slot`. -/
def applyPatches (slot : FilePath) (m : Mutant) (host : String) : IO Unit := do
  match ← patched slot m host with
  | .ok files => for (file, text) in files do IO.FS.writeFile (slot / file) text
  | .error why => throw (IO.userError s!"{m.id}: {why}")

/-- Write the mutant's witness sources. This runs after the registered rows, which therefore see the
checkout's own `tests/` unchanged. -/
def writeWitnesses (slot : FilePath) (m : Mutant) : IO Unit := do
  IO.FS.createDirAll (slot / "tests/wrong_compiler")
  for w in m.witnesses do
    match w with
    | .cli name source _ | .row name source _ => IO.FS.writeFile (slot / witnessPath name) source

/-- Write the witness manifest: the mutant's witness rows named in `rows`, then the checkout's. -/
def writeWitnessManifest (slot : FilePath) (m : Mutant) (rows : List String) : IO Unit := do
  let extra := String.join (m.witnesses.filterMap fun
    | .row name _ expect =>
      if rows.contains name then some s!"wc_{name}\tcon:{witnessPath name}\t{expect}\tslice0\n" else none
    | .cli .. => none)
  let header := "id\tprogram\texpect\tslice\n"
  match (← IO.FS.readFile (slot / "tests/manifest.tsv")).splitOn header with
  | [before, after] => IO.FS.writeFile (slot / witnessManifest) (before ++ header ++ extra ++ after)
  | _ => throw (IO.userError "tests/manifest.tsv does not have exactly one header line")

/-- Whether `code` has the form of a public code (`CORE-CHECK`, `TOOL-FAILURE`). -/
def publicCode (code : String) : Bool :=
  !code.isEmpty && code.all fun c => c.isUpper || c.isDigit || c == '-'

/-- Whether a diagnostic line starts with a public code (`CORE-CHECK: …`, `TOOL-FAILURE: …`). -/
def coded (line : String) : Bool :=
  match line.splitOn ": " with
  | code :: _ :: _ => publicCode code
  | _ => false

/-- The diagnostic line of the native build's replay comparison (`Native.buildSelection`) when
a build's outputs differ from its pinned replay: the one `TOOL-FAILURE` the runner reads as the
compiler's own refusal (the C2 control plants it). `cli_class` in `lib/slice0_common.sh` matches
the same line for the gate's `cli` records. -/
def replayRefusal (line : String) : Bool :=
  ["llvm", "lcb"].any fun b =>
    line == s!"TOOL-FAILURE: incomplete ({b} native build differs from its pinned replay)"

/-! ## Tools

Every nested tool the runner starts goes through one wrapper, `Exec.tool`, at a registered site
(`toolSites`), and is read through a classifier that returns a `ToolClass`. A tool failure or a
timeout at any site makes the verdict `INCOMPLETE`, never a kill, a refusal or a pass. The shell
gates do the same through `bounded_tool` (`lib/bounded.sh`), with the same classes and the same
injection: `CONCRETE_TOOL_FAULT=SITE` makes the tool at `SITE` fail as `CONCRETE_TOOL_FAULT_KIND`
says (`FaultKind`), and the site's own classifier classes that failure. Both wrappers name a
fresh, absent answer file in `BOUNDED_ANSWER`; a check writes its status there when it ran to a
verdict (`Concrete.CheckAnswer`, the seal), and only a status written there is read as its answer
(`answerClass`); the watchdog that starts a witness program writes there how the program ended,
and only a program it reports as run has a status (`programClass`). -/

/-- How a tool ended, as its classifier reads it. -/
inductive ToolClass where
  | ok
  /-- The tool ran and its status is the answer of the code under test (a check that failed, an
  emitter's or a program's status, the compiler's refusal). -/
  | answer (code : Nat)
  /-- The tool itself failed: nothing about the code under test. -/
  | toolFailure
  /-- The bounded run did not finish, or its watchdog lost it. -/
  | timeout
  /-- The run ended from outside: a signal its watchdog did not send, or a status 126 or 127 its
  loader or interpreter may have written (`Outcome.interrupted`). -/
  | interrupted
  deriving BEq, Repr

/-- Why a class says nothing about the code under test (`INCOMPLETE`), or `none`. -/
def ToolClass.unfinished : ToolClass → Option String
  | .toolFailure => some "a tool failure"
  | .timeout => some "did not finish within its bound"
  | .interrupted => some "ended from outside (a signal its watchdog did not send, or a status its loader or interpreter may have written)"
  | _ => none

/-- The class of a run that did not end by itself: `interrupted` for an interruption, `timeout`
for a timeout or a lost watchdog. -/
def Outcome.unfinishedClass : Outcome → ToolClass
  | .interrupted _ => .interrupted
  | _ => .timeout

/-- A tool whose every failure is a tool's (`bounded_tool_class`). -/
def toolClass (r : Run) : ToolClass :=
  match r.outcome with
  | .exited 0 => .ok
  | .exited _ => .toolFailure
  | o => o.unfinishedClass

/-- A nested gate (`bounded_gate_class`): 0 passes, 1 its checks failed, any other status (3, its
INCOMPLETE; 2, it could not set up) is incomplete. -/
def gateClass (r : Run) : ToolClass :=
  match r.outcome with
  | .exited 0 => .ok
  | .exited 1 => .answer 1
  | .exited _ => .toolFailure
  | o => o.unfinishedClass

/-- Whether a line is the sources' own Lean error: at a source position (Lake's
`error: FILE.lean:LINE:COL: …` or Lean's `FILE.lean:LINE:COL: error…`), or an import the sources
name that does not exist (Lake's `error: FILE.lean: bad import '…'`); `lake_class`'s pattern. -/
def positionedError (line : String) : Bool :=
  let at_ (s : String) : Bool := match s.splitOn ":" with
    | file :: l :: c :: _ :: _ => file.endsWith ".lean" && !file.contains ' ' && !file.isEmpty &&
        !l.isEmpty && l.all Char.isDigit && !c.isEmpty && c.all Char.isDigit
    | _ => false
  (line.startsWith "error: " && at_ (line.drop 7).toString) ||
    (line.startsWith "error: " && match (line.drop 7).toString.splitOn ".lean: bad import '" with
      | [file, _] => !file.isEmpty && !file.contains ' '
      | _ => false) ||
    (at_ line && match line.splitOn ": " with
      | _ :: rest :: _ => rest.startsWith "error"
      | _ => false)

/-- Whether a line is Lean's error resolving an import from the build's outputs, at a source
position or not (`unknown module prefix`, `object file … does not exist`, `failed to read file`,
`unknown package`): a missing or unreadable `.olean` or search path, nothing about the sources;
`lake_resolution_error` in `lib/slice0_sources.sh`. -/
def resolutionError (line : String) : Bool :=
  let isPosition (p : String) : Bool := match p.splitOn ":" with
    | [file, l, c] => file.endsWith ".lean" && !l.isEmpty && l.all Char.isDigit && !c.isEmpty && c.all Char.isDigit
    | _ => false
  -- The text after the first `error: `, without Lake's leading `FILE.lean:LINE:COL: `.
  let message := match line.splitOn "error: " with
    | _ :: rest@(_ :: _) =>
      let m := "error: ".intercalate rest
      match m.splitOn ": " with
      | p :: more@(_ :: _) => if isPosition p then ": ".intercalate more else m
      | _ => m
    | _ => ""
  message.startsWith "unknown module prefix '" || message.startsWith "failed to read file '" ||
    message.startsWith "unknown package '" ||
    (message.startsWith "object file '" && (message.splitOn "' of module ").length == 2 &&
      message.endsWith " does not exist")

/-- Whether a Lake or Lean run's output shows the sources' own failure: a Lean error at a source
position (`positionedError`) and no import-resolution error (`resolutionError`). -/
def sourceFailure (out : String) : Bool :=
  !(lines out).any resolutionError && (lines out).any positionedError

/-- A Lake build or a Lean elaboration (`lake_class`): a failure that is the sources' own
(`sourceFailure`) is their outcome (`answer`); any other failure is the tool's. -/
def lakeClass (r : Run) : ToolClass :=
  match r.outcome with
  | .exited 0 => .ok
  | .exited c => if sourceFailure r.out then .answer c.toNat else .toolFailure
  | o => o.unfinishedClass

/-- A check that answers by its status and reports it (`bounded_answer_class`): `answer` is what
it wrote to its answer file (`Concrete.CheckAnswer` for a Lean helper, `answer` in
`stage_interfaces.sh` for the seal), if anything. A status the check reported is its answer; any
other run (Lake or Lean failed before the check answered, the check threw or crashed) is the
tool's failure. -/
def answerClass (answer : Option String) (r : Run) : ToolClass :=
  match r.outcome with
  | .exited c =>
    if answer == some s!"{c}\n" then if c == 0 then .ok else .answer c.toNat
    else .toolFailure
  | o => o.unfinishedClass

/-- The first diagnostic line of a CLI run: the first non-empty line that is not the
`language-rules` version report. -/
def firstDiagnostic (out : String) : String :=
  (((lines out).filter fun l => !l.startsWith "language-rules" && !l.trimAscii.isEmpty).headD "").trimAscii.toString

/-- The class `cli_class` (`lib/slice0_common.sh`) records for a public CLI build of a row (step
`cli`) or for the CLI build a row expects to be refused at a limit (step `cli-limit`). -/
inductive CliClass where
  | ok
  /-- The compiler refuses: exit 1 to 4 with this public code, never `TOOL-FAILURE`. -/
  | refusal (code : String)
  /-- The replay comparison's refusal (`replayRefusal`). -/
  | replayDiffers
  /-- A `TOOL-FAILURE` other than the replay comparison's, or a failure without a refusal class
  and a coded diagnostic: nothing about the compiler. -/
  | toolFailure
  /-- The bounded build did not finish. -/
  | timeout
  deriving BEq

/-- A recorded class, or `none` for a value `cli_class` never writes. -/
def CliClass.parse : String → Option CliClass
  | "ok" => some .ok
  | "replay-differs" => some .replayDiffers
  | "tool-failure" => some .toolFailure
  | "timeout" => some .timeout
  | value => match value.splitOn " " with
    | ["refusal", code] => if publicCode code && code != "TOOL-FAILURE" then some (.refusal code) else none
    | _ => none

/-- The class of a public CLI build that ended by itself (`cli_class`'s rule; `none` for a run that
did not, which `cli_class` records `timeout`): exit 0 `ok`; exit 2 with exactly the replay
comparison's line (`replayRefusal`) `replayDiffers`; exit 1 to 4 with a coded diagnostic other
than `TOOL-FAILURE` `refusal CODE`; anything else `toolFailure`. The CLI's only channel is its
status and diagnostic, so the replay comparison's refusal is recognised from that one line at
this boundary and is a structured class from here on (`Verdict.observed`, `Evidence`). -/
def CliClass.ofExit (r : Run) : Option CliClass :=
  match r.outcome with
  | .exited 0 => some .ok
  | .exited c =>
    let d := firstDiagnostic r.out
    if c == 2 && replayRefusal d then some .replayDiffers
    else if [1, 2, 3, 4].contains c.toNat && coded d && !d.startsWith "TOOL-FAILURE: " then
      some (.refusal ((d.splitOn ": ").headD d))
    else some .toolFailure
  | _ => none

/-- A public CLI build (`cli_class`): exit 1 to 4 with a coded diagnostic other than
`TOOL-FAILURE` is the compiler's refusal, and so is the replay comparison's line
(`replayRefusal`); any other failure (another `TOOL-FAILURE`, such as a failed link, a status
outside 1 to 4 or no coded diagnostic) is a tool failure. -/
def cliClass (r : Run) : ToolClass :=
  match r.outcome, CliClass.ofExit r with
  | .exited c, some (.refusal _) | .exited c, some .replayDiffers => .answer c.toNat
  | _, some .ok => .ok
  | _, some _ => .toolFailure
  | o, none => o.unfinishedClass

/-- A run of a built program (`witnessRun`): the gates' watchdog started the program itself and
wrote how it ended to the answer file (`bounded_exec.py`'s outcome, from the raw wait status).
`exit N` is the program's observation, whatever N (a program may itself exit 124 or 137; the
watchdog writes 126 or 127 as `exit` only when they are the program's own), when N is written as
the watchdog writes it (decimal, no leading zero, below 256); `signal S` (a signal the program
raises itself: SIGABRT, SIGSEGV, …) is the observation 128+S, as a shell reports it; `timeout`
says nothing; `interrupted S` (a signal the watchdog did not send: the host, the OOM killer) and
`loader N` (a 126 or 127 its loader or interpreter may have written) are not the program's own end
(`interrupted`); any other answer (`launch-failed`: the program never ran, a missing or
unexecutable file or a limit that could not be set) or none (the watchdog did not run, or failed)
is a tool's failure, as is a watchdog that did not exit 0. -/
def programClass (answer : Option String) (r : Run) : ToolClass :=
  match r.outcome, answer with
  | .exited 0, some "timeout\n" => .timeout
  | .exited 0, some a =>
    match ((a.dropEnd 1).toString.splitOn " "), a.endsWith "\n" with
    | ["exit", n], true => match decimal n with
      | some c => if c ≥ 256 then .toolFailure else if c == 0 then .ok else .answer c
      | none => .toolFailure
    | ["signal", n], true => match decimal n with
      | some s => if s == 0 || s ≥ 128 then .toolFailure else .answer (128 + s)
      | none => .toolFailure
    | ["interrupted", n], true | ["loader", n], true =>
      if (decimal n).isSome then .interrupted else .toolFailure
    | _, _ => .toolFailure
  | .exited _, _ => .toolFailure
  | o, _ => o.unfinishedClass

/-- How `CONCRETE_TOOL_FAULT=SITE` makes the tool at `SITE` fail (`CONCRETE_TOOL_FAULT_KIND`). The
site's own classifier then classes the failure, as it classes a real one. -/
inductive FaultKind where
  /-- The tool does not run: status 127 and `command not found`, as when it is missing. -/
  | missing
  /-- The tool runs with `lake` on `PATH` replaced by the real Lake run from an empty directory,
  any `-d DIR` dropped (`_bounded_lake_fault`, `lib/bounded.sh`): Lake's own failure against a
  missing workspace (status 1, no source error, no answer). -/
  | lake
  /-- The run's watchdog reports no outcome: for the runner's runs of a built program, whose
  status is the program's observation only when the program ran (`programClass`). The shell
  wrapper has no such kind. -/
  | lost
  deriving BEq, Repr

def FaultKind.name : FaultKind → String
  | .missing => "missing"
  | .lake => "lake"
  | .lost => "lost"

def FaultKind.parse : String → Option FaultKind
  | "missing" => some .missing
  | "lake" => some .lake
  | "lost" => some .lost
  | _ => none

/-- A registered tool site: the file holding its one invocation, the command, from the repository
root, whose run reaches it (`--tool-controls`; empty for the runner's own sites, whose controls
run when this file elaborates, `Controls`), and the failure its control injects: `lake` for a
tool that runs Lake on the workspace (directly, or a nested gate whose first tool does), `missing`
otherwise: `tests:ssa-metering-helper`, `fidelity:probe-build` and `fidelity:control-module` run
`lake env lean` on files importing only Lean's core and each other, which Lake without a workspace
still elaborates, and so does the first run of `fidelity:isolation-module`. `host` is the one target
(`hostTarget`) on whose host the entry reaches the site, `none` when that does not depend on the host. -/
structure ToolSite where
  site : String
  file : String
  entry : String := ""
  fault : FaultKind := .missing
  host : Option String := none

def runnerFile : String := "scripts/checks/compiler/wrong_compiler.lean"
def testsFile : String := "scripts/checks/compiler/tests.sh"
def commonFile : String := "scripts/checks/lib/slice0_common.sh"
def dualFile : String := "scripts/checks/compiler/dual_route_harness.sh"
def dualLibFile : String := "scripts/checks/lib/slice0_dual_route.sh"
def artifactsFile : String := "scripts/checks/compiler/slice0_artifacts.sh"
def trustedFile : String := "scripts/checks/compiler/slice0_trusted_base.sh"
def fidelityFile : String := "scripts/checks/compiler/import_fidelity.sh"
def budgetFile : String := "scripts/checks/compiler/ssa_work_budget.sh"
def rowsEntry : String := "bash scripts/checks/compiler/tests.sh rows"
def gatesEntry : String := "bash scripts/checks/compiler/tests.sh gates"
def verifyEntry : String := "bash scripts/checks/compiler/tests.sh verify"
def auditEntry : String := "bash scripts/checks/compiler/tests.sh audit"
def workspaceEntry : String := "bash scripts/checks/compiler/tests.sh workspace"
def dualEntry : String := "bash scripts/checks/compiler/dual_route_harness.sh"
def artifactsEntry : String := "bash scripts/checks/compiler/slice0_artifacts.sh"
def trustedEntry : String := "bash scripts/checks/compiler/slice0_trusted_base.sh"
def fidelityEntry : String := "bash scripts/checks/compiler/import_fidelity.sh"
def budgetEntry : String := "bash scripts/checks/compiler/ssa_work_budget.sh"

/-- Every nested tool invocation of the runner and of the gates that go through the wrapper:
`tests.sh` with its shared library and the nested dual-route harness, which the runner's
`tests.sh rows` reaches; the workspace shard's nested `import_fidelity.sh` and the gates shard's
nested `ssa_work_budget.sh`;
and the gates whose `build` calls share the wrapper (`slice0_artifacts.sh`,
`slice0_trusted_base.sh`). A name is `lake:NAME` for a site whose control injects the `lake`
failure (`FaultKind.lake`), else the `missing` one (`lost` for the runner's program runs). -/
def toolSites : List ToolSite :=
  let at_ (prefix_ file entry : String) (names : List String) : List ToolSite :=
    names.map fun n => match n.splitOn ":" with
      | ["lake", name] => { site := s!"{prefix_}:{name}", file, entry, fault := .lake }
      | ["lost", name] => { site := s!"{prefix_}:{name}", file, entry, fault := .lost }
      | _ => { site := s!"{prefix_}:{n}", file, entry }
  at_ "runner" runnerFile "" ["reset", "seal", "lake:theorem-build", "lake:build", "lake:cli-build",
    "rows", "witness-rows", "lake:emitter", "lake:emitter-run", "cli-witness", "lost:witness-run", "lake:ranges",
    "lake:enumeration-build", "enumeration-case", "lake:enumeration-trace"] ++
  at_ "common" commonFile rowsEntry ["lake:library-build", "lake:emitter-imports", "lake:emitter",
    "lake:emitter-run", "manifest-validator"] ++
  at_ "tests" testsFile rowsEntry ["manifest-control-validator", "native-build", "backend-limit-build",
    "backend-limit-lcb", "backend-limit-wrong-refusal", "cli-diagnostic", "lake:emitter-full-imports",
    "lake:emitter-full", "lake:emitter-full-run", "help", "cli-output-failure",
    "lake:emitter-planted-imports", "lake:emitter-planted", "lake:emitter-planted-run", "lake:replay-control-exe", "replay-control",
    "nested-control", "lake:dual-route-harness"] ++
  at_ "tests" testsFile workspaceEntry ["lake:import-fidelity", "lake:stage-interface-controls",
    "lake:stage-plant-baseline", "lake:stage-plant-control", "lake:stage-plant-repaired",
    "lake:stage-plant-glob"] ++
  at_ "tests" testsFile verifyEntry ["lake:verify-controls"] ++
  at_ "tests" testsFile auditEntry ["lake:audit-controls", "native-image-kernel"] ++
  (at_ "tests" testsFile verifyEntry ["below-sp", "stack-bound-build"]).map
    ({ · with host := some "aarch64-linux" }) ++
  at_ "tests" testsFile gatesEntry ["lake:concrete-driver", "lake:grammar-certificate",
    "lake:rule-registry", "lake:local-binders", "lake:artifact-encoding-imports", "lake:artifact-encoding",
    "f31-census",
    "lake:stage-end-to-end-audit", "lake:native-image-census-exe", "native-image-census",
    "lake:isa-conformance-exe", "isa-conformance",
    "lake:ssa-metering-imports", "ssa-metering-helper", "lake:ssa-metering",
    "lake:ssa-metering-plant", "lake:ssa-metering-work-plant", "lake:front-end-metering", "lake:ssa-work-budget",
    "lake:missing-import", "lake:slice1-driver-controls", "split-llvm-build", "lake:span-scaling",
    "lake:lexer-digit-limit", "lake:ssa-zero-budget", "lake:lexer-stream", "lake:frontend-fuzz-exe",
    "frontend-fuzz", "manifest-refusal", "stack-policy", "stack-policy-order",
    "comment-work", "nesting-limit", "token-limit", "stack-control", "token-length",
    "lake:publication-control", "ssa-default-limit",
    "ssa-tight-limit", "ssa-override-build", "ssa-manifest-refusal", "pin-only-build",
    "bound-launcher-build", "lake:runtime-receipt"] ++
  at_ "dual" dualFile dualEntry ["lake:library-build", "lake:runtime-receipt", "cli-answer",
    "lake:native-trace-check", "cli-refusal", "sigabrt-build", "lake:control-build",
    "lake:nested-harness"] ++
  at_ "dual" dualLibFile dualEntry ["lake:emitter", "lake:emitter-run", "manifest-validator",
    "bound-build", "verify-build", "observe"] ++
  at_ "artifacts" artifactsFile artifactsEntry ["native-build", "sanitize-build", "control-build",
    "control-sanitize-build"] ++
  at_ "trusted" trustedFile trustedEntry ["lake:audit-tool", "audit-link", "audit-run"] ++
  at_ "fidelity" fidelityFile fidelityEntry ["workspace-modules", "lake:library-build",
    "packages-dir", "probe-build", "control-module", "lake:control-probe", "lake:control-census",
    "lake:sealed-census", "lake:control-counts", "lake:exports", "lake:census", "lake:owners",
    "lake:lcb-main-build", "lake:main-shadow", "isolation-module", "lake:isolation-clean",
    "lake:isolation-model", "lake:isolation"] ++
  at_ "budget" budgetFile budgetEntry ["lake:bench"]

/-- The shell files that invoke registered tools, each through `bounded_tool` (or `build`, which
calls it) with the site as a literal: the files of the registry's shell sites. -/
def toolFiles : List String := ((toolSites.filter (·.file != runnerFile)).map (·.file)).eraseDups

/-- The gate prefixes of the shell sites (`tests`, `common`, …). -/
def sitePrefixes : List String :=
  ((toolSites.filter (·.file != runnerFile)).map fun t => (t.site.splitOn ":").headD "").eraseDups

/-- A context of `shellCode`: code (at the top, or inside a command substitution `$( … )`, with the
depth of the parentheses opened in it), or a double-quoted string. -/
inductive ShellContext where
  | code (substitution : Option Nat)
  | quoted

/-- Whether a shell word may start after `c`: whitespace or a metacharacter. -/
def wordBreak (c : Char) : Bool := c.isWhitespace || ";&|()<>".contains c

/-- The code of a shell file, parsed rather than matched: its text with every comment (a `#` that
starts a word), single-quoted string, double-quoted string, backslash-escaped character and
here-document body (after `<<DELIM` or `<<-DELIM`, its delimiter one shell word, quoted or not,
whose quoted parts may hold spaces, up to the line that is DELIM)
replaced by spaces, newlines kept. The code of a command substitution `$( … )` stays code, inside
double quotes too. A `case` pattern's `)` inside a command substitution ends it early; no
registered file has one. -/
partial def shellCode (text : String) : String := Id.run do
  let cs := text.toList.toArray
  let blank (c : Char) : Char := if c == '\n' then '\n' else ' '
  let mut out : Array Char := #[]
  let mut stack : List ShellContext := [.code none]
  let mut pending : List (String × Bool) := []
  let mut i := 0
  while i < cs.size do
    let c := cs[i]!
    let next := cs[i + 1]?
    match stack with
    | .quoted :: rest =>
      if c == '\\' then out := out.push ' ' |>.push (blank (next.getD ' ')); i := i + 2
      else if c == '"' then out := out.push ' '; stack := rest; i := i + 1
      else if c == '$' && next == some '(' then out := out.push ' ' |>.push ' '; stack := .code (some 0) :: stack; i := i + 2
      else out := out.push (blank c); i := i + 1
    | .code depth :: rest =>
      let wordStart := i == 0 || wordBreak cs[i - 1]!
      if c == '\\' then out := out.push ' ' |>.push (blank (next.getD ' ')); i := i + 2
      else if c == '\'' then
        let mut j := i + 1
        while j < cs.size && cs[j]! != '\'' do j := j + 1
        for k in [i:min (j + 1) cs.size] do out := out.push (blank cs[k]!)
        i := j + 1
      else if c == '"' then out := out.push ' '; stack := .quoted :: stack; i := i + 1
      else if c == '#' && wordStart then
        while i < cs.size && cs[i]! != '\n' do out := out.push ' '; i := i + 1
      else if c == '$' && next == some '(' then out := out.push ' ' |>.push ' '; stack := .code (some 0) :: stack; i := i + 2
      else if c == '(' && depth.isSome then out := out.push c; stack := .code (depth.map (· + 1)) :: rest; i := i + 1
      else if c == ')' && depth == some 0 then out := out.push ' '; stack := rest; i := i + 1
      else if c == ')' && depth.isSome then out := out.push c; stack := .code (depth.map (· - 1)) :: rest; i := i + 1
      else if c == '<' && next == some '<' && cs[i + 2]? == some '<' then
        -- A here-string: code.
        out := out.push c |>.push c |>.push c; i := i + 3
      else if c == '<' && next == some '<' then
        -- A here-document: its delimiter word, then its body after the end of this line.
        let mut j := i + 2
        let dash := cs[j]? == some '-'
        if dash then j := j + 1
        while j < cs.size && (cs[j]! == ' ' || cs[j]! == '\t') do j := j + 1
        -- The delimiter is one shell word: a quoted part may hold spaces or metacharacters
        -- (`<<'END OF IT'`); quotes and backslashes are removed.
        let mut delim : List Char := []
        while j < cs.size && !wordBreak cs[j]! do
          let q := cs[j]!
          if q == '\'' || q == '"' then
            j := j + 1
            while j < cs.size && cs[j]! != q do delim := delim ++ [cs[j]!]; j := j + 1
            j := j + 1
          else if q == '\\' then
            if j + 1 < cs.size then delim := delim ++ [cs[j + 1]!]
            j := j + 2
          else delim := delim ++ [q]; j := j + 1
        for _ in [i:j] do out := out.push ' '
        pending := pending ++ [(String.ofList delim, dash)]
        i := j
      else if c == '\n' && !pending.isEmpty then
        out := out.push '\n'
        i := i + 1
        for (delim, dash) in pending do
          let mut done := false
          while !done && i < cs.size do
            let mut j := i
            while j < cs.size && cs[j]! != '\n' do j := j + 1
            let line := String.ofList (cs.extract i j).toList
            let line := if dash then (line.dropWhile (· == '\t')).toString else line
            for k in [i:min (j + 1) cs.size] do out := out.push (blank cs[k]!)
            i := j + 1
            done := line == delim
        pending := []
      else out := out.push c; i := i + 1
    | [] => out := out.push c; i := i + 1
  return String.ofList out.toList

-- A quoted delimiter holding a space ends at its own line, not at a shorter word's: the site
-- after it is code.
#guard shellCode "cat <<'END X'\nEND\ntests:hidden\nEND X\nbounded_tool tests:seen\n" ==
  "cat          \n   \n            \n     \nbounded_tool tests:seen\n"
#guard shellCode "cat <<\"A\"B\nx\nAB\ny\n" == "cat       \n \n  \ny\n"

/-- The words of a shell file's code (`shellCode`), split at whitespace and metacharacters. -/
def shellWords (text : String) : List String :=
  ((shellCode text).split wordBreak).toList.map (·.toString) |>.filter (!·.isEmpty)

/-- The site literals of a shell file: every word of its code (`shellWords`: no comment, no quoted
string, no here-document) of the form `PREFIX:NAME` with a registered prefix (`sitePrefixes`) and
a name of lowercase letters, digits and `-`. -/
def siteWords (text : String) : List String :=
  (shellWords text).filter fun w => match w.splitOn ":" with
    | [p, n] => sitePrefixes.contains p && !n.isEmpty &&
        n.all fun c => c.isLower || c.isDigit || c == '-'
    | _ => false

/-- The registry against the shell files at `root`: every site of a file occurs there exactly
once, every site literal there is registered for it, no shell site has a fault kind the shell
wrapper lacks (`lost`), and every tracked shell file that calls `bounded_tool` is a registered
file. -/
def siteProblems (root : FilePath) : IO (List String) := do
  let mut bad := []
  for file in toolFiles do
    let words := siteWords (← IO.FS.readFile (root / file))
    let registered := (toolSites.filter (·.file == file)).map (·.site)
    for site in registered do
      let n := (words.filter (· == site)).length
      if n != 1 then bad := bad ++ [s!"{file}: {n} invocations of the site {site}"]
    for w in words.eraseDups do
      unless registered.contains w do bad := bad ++ [s!"{file}: unregistered site {w}"]
  let sites := toolSites.map (·.site)
  unless sites.eraseDups.length == sites.length do bad := bad ++ ["two registered sites share a name"]
  for t in toolSites do
    if t.file != runnerFile && t.fault == .lost then bad := bad ++ [s!"{t.site}: the shell wrapper has no `lost` fault"]
  let tracked ← IO.Process.output { cmd := "git", args := #["ls-files", "--", "*.sh"], cwd := some root }
  if tracked.exitCode != 0 then bad := bad ++ ["git ls-files failed"]
  for file in (lines tracked.stdout).filter (!·.isEmpty) do
    if file == "scripts/checks/lib/bounded.sh" || toolFiles.contains file then continue
    if (shellWords (← IO.FS.readFile (root / file))).contains "bounded_tool" then bad := bad ++ [s!"{file} calls bounded_tool but is not a registered file"]
  return bad

/-- How the runner starts processes: `run SITE CWD SECS GRACE SCRIPT ENV` (the real one is
`bounded`), the site where a failure is injected and its kind (`CONCRETE_TOOL_FAULT`,
`CONCRETE_TOOL_FAULT_KIND`), and `lakeFault`, the script run with Lake failing against a missing
workspace (`FaultKind.lake`). Every process the runner starts during a measurement goes through
`Exec.tool`. -/
structure Exec where
  run : String → FilePath → Nat → Nat → String → Array (String × Option String) → IO Run
  fault : Option (String × FaultKind)
  lakeFault : String → String

/-- The real processes, under the gates' watchdog from the checkout `base`; a `lake` fault puts
`bounded.sh`'s Lake against a missing workspace first on `PATH`. -/
def Exec.real (base : FilePath) (fault : Option (String × FaultKind)) : Exec :=
  { run := fun _ cwd secs grace script env => bounded base cwd secs grace script env, fault
    lakeFault := fun script =>
      s!"BOUNDED_PARENT=\"$\{TMPDIR:-/tmp}\" && source {quote (base / "scripts/checks/lib/bounded.sh").toString} && " ++
      s!"PATH=\"$(_bounded_lake_fault):$PATH\" && {script}" }

/-- The wrapper: run the tool at `site` (registered in `toolSites`) and class how it ended, with
`BOUNDED_ANSWER` naming a fresh, absent answer file next to `cwd`; `classify` reads what the
tool wrote there (`answerClass`, `programClass`; a file over 16 bytes is no answer) and the run. An injected
failure at `site` fails it as its kind says (`FaultKind`) and is classed by the same classifier. A site that is not registered is the
runner's own error. -/
def Exec.tool (x : Exec) (site : String) (classify : Option String → Run → ToolClass) (cwd : FilePath)
    (secs grace : Nat) (script : String) (env : Array (String × Option String) := #[]) :
    IO (Run × ToolClass) := do
  unless toolSites.any (·.site == site) do throw (IO.userError s!"unregistered tool site {site}")
  let answer : FilePath := cwd.toString ++ ".answer"
  if ← answer.pathExists then IO.FS.removeFile answer
  let env := env.push ("BOUNDED_ANSWER", some answer.toString)
  let injected := x.fault.bind fun (s, kind) => if s == site then some kind else none
  let r ← match injected with
    | some .missing => pure ⟨.exited 127, s!"bounded_tool: injected failure at {site}: command not found"⟩
    | some .lost => pure ⟨.lost, s!"bounded_tool: injected failure at {site}: no outcome"⟩
    | some .lake => x.run site cwd secs grace (x.lakeFault script) env
    | none => x.run site cwd secs grace script env
  -- An answer is a status and a newline: a larger file is no answer (read at most 16 bytes).
  let reported ← if ← answer.pathExists then
      if (← answer.metadata).byteSize ≤ 16 then some <$> IO.FS.readFile answer else pure none
    else pure none
  if ← answer.pathExists then IO.FS.removeFile answer
  return (r, classify reported r)

/-- The run of a built witness executable `exe`, its stderr written to `stderr` and its stdout
discarded: the gates' watchdog (`bounded_exec.py`, the slot's copy, which no mutant changes)
starts `exe` itself, under a 10-second budget, no core and a 1024 MiB address-space cap
(`--limits`, as the gates' `observe`), and writes how it ended to the answer file
(`programClass`): `exit N` only when `exe` ran. -/
def witnessRun (x : Exec) (slot exe stderr : FilePath) : IO (Run × ToolClass) :=
  x.tool "runner:witness-run" programClass slot 30 5
    ("exec python3 -I scripts/checks/lib/bounded_exec.py --timeout 10 --kill-after 5 " ++
      "--status \"$BOUNDED_ANSWER\" --limits 1024 -- \"$WC_EXE\" 2>\"$WC_STDERR\" >/dev/null")
    #[("WC_EXE", some exe.toString), ("WC_STDERR", some stderr.toString)]

/-- The `concrete build` observation of one witness on both backends (`lcb exit S stderr N; llvm
exit S stderr N`), or why it says nothing about the compiler (`.error`, an `INCOMPLETE` reason).
The build is classed as the gates class a public CLI build (`cliClass`, `cli_class`): a failed
build is `refused CODE: DIAGNOSTIC` when it is the compiler's refusal (one of the CLI's refusal
classes, `Refusal.exitCode` 1 to 4, with a coded diagnostic other than `TOOL-FAILURE`, or the
replay comparison's line, `replayRefusal`); any other failure (another `TOOL-FAILURE`, such as a
failed link, a missing or unrunnable CLI, a status outside 1 to 4 or no coded diagnostic) is a
tool failure, and so is a build that does not finish. Each executable runs through `witnessRun`:
its status is the program's observation only when the watchdog that started it reports that it
ran (`programClass`), whatever the status (a program may itself exit 124, 127 or 137); a run that
does not finish, a program that never ran, or an executable the successful build did not publish,
says nothing. -/
def observeCli (x : Exec) (slot : FilePath) (name : String) (secs : Nat) : IO (Except String (String × Bool)) := do
  let out := s!"wc-out/{name}"
  let (built, cls) ← x.tool "runner:cli-witness" (fun _ => cliClass) slot secs 60
    "rm -rf \"$WC_OUT\" && mkdir -p wc-out && exec .lake/build/bin/concrete build \"$WC_SOURCE\" -o \"$WC_OUT\""
    #[("WC_SOURCE", some (witnessPath name)), ("WC_OUT", some out)]
  if let some why := cls.unfinished then
    return .error s!"concrete build {name}: {why}: {clip 200 (firstDiagnostic built.out)}"
  if let .answer code := cls then
    return .ok (s!"refused {code}: {firstDiagnostic built.out}", CliClass.ofExit built == some .replayDiffers)
  let mut parts := []
  for backend in ["lcb", "llvm"] do
    let exe := slot / out / s!"{backend}.exe"
    let stderr := slot / out / s!"{backend}.stderr"
    unless ← exe.pathExists do return .error s!"{name}: the build published no {backend}.exe"
    let (_, cls) ← witnessRun x slot exe stderr
    let status ← match cls with
      | .ok => pure 0
      | .answer c => pure c
      | _ => return .error s!"{name}: the {backend} executable: {(cls.unfinished).getD "?"}"
    let bytes := (← IO.FS.readBinFile stderr).size
    parts := parts ++ [s!"{backend} exit {status} stderr {bytes}"]
  return .ok ("; ".intercalate parts, false)

/-- The `x86_64-linux`-style target of the host, as `slice0_common.sh` selects it. -/
def hostTarget (slot : FilePath) : IO String := do
  let r ← sh slot "uname -s; uname -m"
  match (lines r.out).map (·.trimAscii.toString) with
  | "Linux" :: "x86_64" :: _ => pure "x86_64-linux"
  | "Linux" :: "aarch64" :: _ => pure "aarch64-linux"
  | "Darwin" :: "arm64" :: _ => pure "aarch64-macos"
  | _ => throw (IO.userError s!"unsupported host {r.out}")

/-- What the records of a row show (`rowClass`), or what an emit's exit status shows
(`emitClass`). -/
inductive RowClass where
  | ok
  /-- The registered compiler refuses the row (`slice0_bir.lean`'s `compilerRefused`). -/
  | refused
  /-- An observation differs from the row's expectation. -/
  | differs
  /-- A step that says nothing about the compiler: a timeout, a lost run, a tool failure. -/
  | incomplete (why : String)
  /-- A step has no record: the gate stopped before it. -/
  | unobserved

/-- The class of an emit's exit status (`slice0_bir.lean`): 0, the expectation holds; 19
(`compilerRefused`), the registered compiler refuses the row; 1 and 10 to 18 except 17, an
observation that differs. Every other status says nothing about the compiler: an unusable input
or expectation (2), an unavailable backend profile (17) or any status the emitter never answers. A
status counts only when the emitter reported it (`answerClass`, `bounded_answer_class`). -/
def emitClass (code : Nat) : RowClass :=
  if code == 0 then .ok
  else if code == 19 then .refused
  else if code == 1 || (10 ≤ code && code ≤ 18 && code != 17) then .differs
  else .incomplete s!"the emitter exited {code}"

/-- The witness rows through the narrow registered emitter (`slice0_bir.lean`, which imports
`Concrete.Stages`, not the fixtures), as `tests.sh` runs a `con:` row's emit step. Used when
`tests.sh rows` cannot run because the fixtures of the library `Concrete` fail to build. This
is the emit step only (the BIR and Memory oracles against the row's expectation); the native
step of `tests.sh` does not run. Each entry is a row whose emit refuses or differs, with its name,
classified by the exit status the emitter reported (`answerClass`, `emitClass`); `.error`: a step
did not finish or says nothing about the compiler. -/
def emitterRows (x : Exec) (slot : FilePath) (m : Mutant) : IO (Except String (List (RowClass × String × String))) := do
  let rows := m.witnesses.filterMap fun | .row n src e => some (n, src, e) | .cli .. => none
  if rows.isEmpty then return .ok []
  let dir := "wc-out/emitter"
  let (elaborate, cls) ← x.tool "runner:emitter" (fun _ => lakeClass) slot 900 60
    (s!"mkdir -p {dir} && cp scripts/checks/compiler/slice0_bir.lean {dir}/Emitter.lean && " ++
    s!"echo 'import Emitter' >{dir}/Run.lean && exec lake env lean -DwarningAsError=true --root={dir} -o {dir}/Emitter.olean {dir}/Emitter.lean")
  if let some why := cls.unfinished then return .error s!"the narrow emitter's elaboration: {why}"
  if cls != .ok then
    throw (IO.userError s!"the narrow emitter does not elaborate: {clip 200 (tailLines 1 elaborate.out)}")
  let target ← hostTarget slot
  let mut failures := []
  for (name, _, expect) in rows do
    let path := witnessPath name
    let (r, cls) ← x.tool "runner:emitter-run" answerClass slot 300 60
      (s!"exec lake env bash -c 'LEAN_PATH=\"$1:$LEAN_PATH\" exec lean --run \"$1/Run.lean\" \"$\{@:2}\"' _ {dir} " ++
      s!"source {path} {path} wc-out/row-{name} {target} {expect}")
    let code ← match cls with
      | .ok => pure 0
      | .answer c => pure c
      | _ => return .error s!"the narrow emitter on {name}: {(cls.unfinished).getD "?"}"
    match emitClass code with
    | .ok | .unobserved => pure ()
    | .incomplete why => return .error s!"emitter {name}: {why}"
    | c => failures := failures ++ [(c, name, s!"emitter {name} (exit {code}): {clip 200 (tailLines 1 r.out)}")]
  return .ok failures

/-- What a witness difference or a registered row's failure shows the compiler doing to a
program the pristine compiler accepts. -/
inductive Effect where
  /-- A different observation of a built program, or a different verdict on a program the
  pristine compiler refuses (accepting it, or refusing it differently). -/
  | miscompiles
  /-- A refusal at compile time, by the compiler or one of its run-time checks. -/
  | refuses
  deriving BEq

/-- The effect of a CLI witness's difference: the pristine observation is `expected`. -/
def cliEffect (observed expected : String) : Effect :=
  if observed.startsWith "refused" && !expected.startsWith "refused" then .refuses
  else .miscompiles

/-- What refused: the validator a `stage validation failed` refusal names, or the public code. -/
def refusalReason (text : String) : String :=
  match text.splitOn "stage validation failed: " with
  | _ :: rest :: _ => s!"validator {((rest.splitOn " ").headD rest).replace ")" ""}"
  | _ =>
    match ["TOOL-FAILURE", "BACKEND-LIMIT", "BACKEND-PROFILE", "INTERNAL", "CORE-CHECK", "SYNTAX"].find?
        (fun code => (text.splitOn code).length > 1) with
    | some code => code
    | none => "unclassified"

/-- One build error: its text, what Lean's ranges attribute it to (`attributeError`) and the kind of
that: `theorem` (a declaration Lean records as a theorem), `declaration` (any other declaration),
`command` (a command that declares nothing with a range: an `example`, a `#guard`, a `#check`),
`lint` (a linter's error: `This simp argument is unused`, `linter.…`, which only says that a proof
script changed shape, wherever it lies) or `none` (no position, or a position no range of its
file contains). -/
structure BuildError where
  text : String
  decl : String
  kind : String

/-- A source range Lean records for a file (`declaration_ranges.lean`): its start and exclusive
end, as (line, column), and what it is: a declaration (`kind` `theorem` or `other`, its name) or
a command (`kind` `command`). -/
structure SourceRange where
  file : String
  kind : String
  name : String
  start : Nat × Nat
  stop : Nat × Nat

/-- Whether `(line, column)` lies in `r` (start included, end excluded). -/
def SourceRange.holds (r : SourceRange) (pos : Nat × Nat) : Bool :=
  (r.start.1 < pos.1 || (r.start.1 == pos.1 && r.start.2 ≤ pos.2)) &&
    (pos.1 < r.stop.1 || (pos.1 == r.stop.1 && pos.2 < r.stop.2))

/-- The ranges `declaration_ranges.lean` printed, or the line it printed that is not one: each line
`command FILE L C L' C'` or `declaration FILE KIND NAME L C L' C'` with decimal positions, a KIND
`theorem` or `other`, a non-empty name, and an end after its start. -/
def parseRanges (out : String) : Except String (List SourceRange) :=
  ((lines out).filter (!·.isEmpty)).mapM fun l =>
    let pos (a b c d : String) : Option ((Nat × Nat) × (Nat × Nat)) := do
      let p := (← decimal a, ← decimal b)
      let q := (← decimal c, ← decimal d)
      if p.1 < q.1 || (p.1 == q.1 && p.2 < q.2) then some (p, q) else none
    match l.splitOn "\t" with
    | ["command", file, a, b, c, d] => match pos a b c d with
      | some (p, q) => .ok ⟨file, "command", "", p, q⟩
      | none => .error s!"a malformed command range: {clip 80 l}"
    | ["declaration", file, kind, name, a, b, c, d] =>
      match pos a b c d, ["theorem", "other"].contains kind && !name.isEmpty with
      | some (p, q), true => .ok ⟨file, kind, name, p, q⟩
      | _, _ => .error s!"a malformed declaration range: {clip 80 l}"
    | _ => .error s!"not a range: {clip 80 l}"

/-- The file and position of a Lake error line's body (`FILE.lean:LINE:COLUMN: …`, after Lake's
`error: ` and any leading `./`), if it has one. -/
def errorPosition (body : String) : Option (String × Nat × Nat) :=
  match body.splitOn ":" with
  | file :: l :: c :: _ :: _ =>
    if file.endsWith ".lean" && !file.contains ' ' then
      match decimal l, decimal c with
      | some line, some column => some (file, line, column)
      | _, _ => none
    else none
  | _ => none

/-- What Lean's own ranges attribute an error at `pos` of `file` to: the innermost declaration
range of the file that holds it (a theorem's `theorem NAME`, any other declaration's `NAME`), else
the innermost command range that holds it (the command's first line in `text`, the file's source),
else nothing (`none`). Never a backward search for a line that looks like a declaration: an error
in a command after a theorem (`#check missingName` below `theorem good`) lies in that command's
range, not in the theorem's. -/
def attributeError (ranges : List SourceRange) (text file : String) (pos : Nat × Nat) : String × String :=
  let holding := ranges.filter fun r => r.file == file && r.holds pos
  -- Lean's ranges nest or are disjoint: the innermost of those that hold `pos` starts last.
  let innermost (rs : List SourceRange) : Option SourceRange :=
    rs.foldl (fun best r => match best with
      | some b => if b.start.1 < r.start.1 || (b.start.1 == r.start.1 && b.start.2 < r.start.2) then some r else some b
      | none => some r) none
  match innermost (holding.filter (·.kind != "command")), innermost (holding.filter (·.kind == "command")) with
  | some d, _ => if d.kind == "theorem" then (s!"theorem {d.name}", "theorem") else (d.name, "declaration")
  | none, some c => (clip 110 (((lines text)[c.start.1 - 1]?).getD "?"), "command")
  | none, none => ("?", "none")

/-- The failing modules and the errors of a Lake build's log, each error attributed by Lean's own
ranges (`attributeError`): `declaration_ranges.lean` elaborates every source file a positioned error
names, at the tool site `runner:ranges`, from the checkout `base` in the worktree `slot`. `.error`
when the ranges are unavailable (the helper failed or did not finish, or printed something that
is not a range): the build's errors are then attributed to nothing, which makes the verdict
`INCOMPLETE`. -/
def parseBuild (x : Exec) (base slot : FilePath) (secs : Nat) (log : String) :
    IO (Except String (List String × List BuildError)) := do
  let failing := (lines log).filterMap fun l =>
    if l.startsWith "✖" then
      match l.splitOn "Building " with
      | [_, rest] => some ((rest.splitOn " ").headD rest)
      | _ => some (clip 80 l)
    else none
  let bodies := (lines log).filterMap fun l =>
    if l.startsWith "error: " && !l.startsWith "error: build failed" then
      let body := (l.drop 7).toString
      some (if body.startsWith "./" then (body.dropWhile (fun c => c == '.' || c == '/')).toString else body)
    else none
  let mut files : List String := []
  for b in bodies do
    if let some (file, _) := errorPosition b then
      if !files.contains file && (← (slot / file).pathExists) then files := files ++ [file]
  let ranges ← if files.isEmpty then pure [] else do
    let helper := base / "scripts/checks/compiler/declaration_ranges.lean"
    let (r, cls) ← x.tool "runner:ranges" (fun _ => toolClass) slot secs 60
      s!"exec lake env lean --run {quote helper.toString} {" ".intercalate (files.map quote)}"
    if let some why := cls.unfinished then
      return .error s!"the declaration ranges: {why}: {clip 200 (tailLines 1 r.out)}"
    match parseRanges r.out with
    | .ok ranges => pure ranges
    | .error why => return .error s!"the declaration ranges: {why}"
  let mut errors := []
  for body in bodies do
    let (decl, kind) ← match errorPosition body with
      | some (file, line, column) =>
        if files.contains file then pure (attributeError ranges (← IO.FS.readFile (slot / file)) file (line, column))
        else pure ("?", "none")
      | none => pure ("-", "none")
    let lint := (body.splitOn "This simp argument is unused").length > 1 || (body.splitOn "linter.").length > 1
    errors := errors ++ [{ text := body, decl, kind := if lint then "lint" else kind }]
  return .ok (failing.eraseDups, errors)

/-- What holds a build's errors of the kinds `kinds` (`BuildError.decl`), without duplicates. -/
def declarations (errors : List BuildError) (kinds : List String) : List String :=
  ((errors.filter fun e => kinds.contains e.kind).map (·.decl)).eraseDups

/-- The positive evidence that a theorem build stopped the mutant: the theorems whose own source
range, as Lean records it, holds a Lean error (`attributeError`), linters' errors excepted. A build
that fails only elsewhere (another declaration, an `example`, a `#check`, a position no range
holds) shows no theorem stopping it: `none`, which makes the verdict `INCOMPLETE`. -/
def theoremKill (errors : List BuildError) : Option (List String) :=
  match declarations errors ["theorem"] with
  | [] => none
  | decls => some decls

/-- The positive evidence that the default build's fixtures stopped the mutant: the declarations
and commands whose Lean range holds an error (linters' excepted); `none` when no range holds one. -/
def fixtureKill (errors : List BuildError) : Option (List String) :=
  match declarations errors ["theorem", "declaration", "command"] with
  | [] => none
  | decls => some decls

/-- One outcome record of a `tests.sh` run (`record_outcome` in `lib/slice0_common.sh`, enabled by
`CONCRETE_TEST_OUTCOMES`): a row's `emit`, `build` (native) and `llvm`/`lcb` run statuses, the
status of each build the gate makes before its rows (`library build`, LCB's command line; each
`build` of a name that is not a row's, such as each step of an emitter's compilation), and the
gate's `fail` flag and `exit` status. -/
structure Record where
  name : String
  step : String
  value : String

/-- The records a run wrote, or why they cannot be read: a missing file, a last line without its
newline (an interrupted write) or a line that is not three non-empty tab-separated fields. -/
def readRecords (path : FilePath) : IO (Except String (List Record)) := do
  unless ← path.pathExists do return .error s!"no outcome records in {path}"
  let text ← IO.FS.readFile path
  unless text.endsWith "\n" do return .error s!"the last outcome record in {path} is truncated"
  let mut records := []
  for line in ((text.splitOn "\n").dropLast) do
    match line.splitOn "\t" with
    | [name, step, value] =>
      if name.isEmpty || step.isEmpty || value.isEmpty then
        return .error s!"an outcome record with an empty field: {clip 80 line}"
      records := records ++ [⟨name, step, value⟩]
    | _ => return .error s!"an outcome record that is not three fields: {clip 80 line}"
  return .ok records

/-- The value of the first record `name step`, as a number. -/
def recorded (records : List Record) (name step : String) : Option Nat :=
  (records.find? fun r => r.name == name && r.step == step).bind (·.value.toNat?)

/-- What the records of the row `name` show, read by the form `tests.sh` recorded for it before its
emit (`expect`: `runs` or `emit-only`, `emit_twice`): its emit (`emitClass`); then, for a row that
runs, its native build (a failure is a tool failure, or a crash of the mutated LCB command line,
which the status does not tell apart, so it is never a verdict on the compiler) and its two runs,
each `ok`, `differs` or `incomplete` (any other value, on either backend, is `incomplete`: one
backend's `differs` beside a malformed record is no observation); an emit-only row has no other
record under its name. A row without a recorded form, or with one `tests.sh` never writes, is
`incomplete`. -/
def rowClass (records : List Record) (name : String) : RowClass :=
  let value (step : String) := (records.find? fun r => r.name == name && r.step == step).map (·.value)
  let runValues := ["ok", "differs", "incomplete"]
  match value "expect", value "emit" with
  | none, _ => .incomplete "no recorded form (expect)"
  | some _, none => .unobserved
  | some form, some code =>
    match code.toNat?.map emitClass with
    | none => .incomplete s!"emit status {code}"
    | some .ok =>
      match form with
      | "emit-only" =>
        if ["build", "llvm", "lcb"].any (value · |>.isSome) then .incomplete "a run record on an emit-only row"
        else .ok
      | "runs" =>
        match value "build" with
        | none => .unobserved
        | some "0" =>
          match value "llvm", value "lcb" with
          | none, _ | _, none => .unobserved
          | some l, some c =>
            if !runValues.contains l || !runValues.contains c then .incomplete s!"run records {clip 20 l} and {clip 20 c}"
            else if l == "incomplete" || c == "incomplete" then .incomplete "a run did not finish"
            else if l == "differs" || c == "differs" then .differs
            else .ok
        | some c => .incomplete s!"the native build exited {c} (a tool failure or a crash of the mutated LCB command line; not classified)"
      | f => .incomplete s!"an unknown form `{clip 20 f}`"
    | some c => c

/-- The builds a `tests.sh` run recorded outside its rows (`NAME build RC` of a name with no `expect`
or `emit` record: `library`, LCB's command line; the driver's `build`; each step of
`compiled_emitter`), with their recorded statuses. -/
def gateBuilds (records : List Record) : List (String × String) :=
  let rowNames := (records.filter fun r => r.step == "emit" || r.step == "expect").map (·.name)
  (records.filter fun r => r.step == "build" && !rowNames.contains r.name).map
    fun r => (r.name, r.value)

/-- The builds of the gate's own (`gateBuilds`) whose recorded status is not 0. -/
def failedGateBuilds (records : List Record) : List String :=
  ((gateBuilds records).filter (·.2 != "0")).map (·.1)

/-- A `tests.sh rows` run read from its exit status and records (`readRows`). -/
structure RowsRun where
  /-- Every build the gate recorded outside its rows passed (`gateBuilds`): LCB's command line,
  the driver, and each emitter's imports and elaboration, the full-import emitter's imports being
  the library root `Concrete` with the `Concrete.Certificate` fixtures. Only then do rows run. -/
  runnable : Bool
  exit : Nat
  /-- Each row with records, and its class. -/
  rows : List (String × RowClass)
  /-- The checks that recorded their own failure (`NAME check failed`, `check_failed`). -/
  checks : List String
  /-- The run stopped at a row the compiler refuses, and that is the last record: the row's name and
  the record that shows the refusal (`emit 19`, or `cli CLASS` for its public CLI build's class,
  `CliClass.refusal` or `.replayDiffers`). -/
  stoppedByRefusal : Option (String × String)

/-- The steps a `tests.sh` run records (`record_outcome`, `check_failed`). -/
def recordSteps : List String := ["expect", "build", "cli", "cli-limit", "emit", "llvm", "lcb", "check", "fail", "exit"]

/-- The rows whose own records show an observation that differs (`RowClass.differs`). -/
def RowsRun.differing (run : RowsRun) : List String :=
  (run.rows.filter fun (_, c) => c matches .differs).map (·.1)

/-- Read a `tests.sh rows` run that exited `code`, 0 or 1: any other status, the gate's
INCOMPLETE (3) included, has already made the verdict `INCOMPLETE` (`gateClass`). A run is read
only from records that show it positively; every other run is `.error`, the reason it is
`INCOMPLETE`:
- the records are well formed: each step of each name is recorded once, every step is one
  `tests.sh` writes (`recordSteps`), the gate recorded its exit (equal to `code`), its `fail` flag
  (0 or 1) and the library build, every build of the gate's own (`gateBuilds`) has a decimal exit
  status below 256, as `bounded` reads one, every check record is `failed`, every public CLI build has a
  class `cli_class` writes, and no row is incomplete (`rowClass`) nor any CLI build a tool failure
  or a timeout;
- a passing run (exit 0) passed every build of its own (`gateBuilds`), ran at least one row, observed every row it began
  (each step its form needs, `rowClass`), and recorded no failure: its `fail` flag is 0, no row
  differs, no check failed and nothing stopped it;
- a failing run (exit 1) shows why: rows that differ, checks that recorded their failure, a stop
  at the compiler's refusal of a row, or a build of the gate's own that failed (`gateBuilds`; no row
  ran); its `fail` flag is 1 exactly when some check or some row's run recorded its failure (a
  row's emit that differs, or a failed build, stops the gate without the flag). A failure the gate
  reports without such a record (a command that failed outside every check and every recorded
  build) says nothing about the compiler. -/
def readRows (code : Nat) (records : List Record) : Except String RowsRun := do
  let keys := records.map fun r => (r.name, r.step)
  unless keys.eraseDups.length == keys.length do
    let dup := (keys.filter fun k => (keys.filter (· == k)).length > 1).headD ("", "")
    throw s!"two records of {dup.1} {dup.2}"
  if let some r := records.find? (!recordSteps.contains ·.step) then
    throw s!"an unknown record step `{clip 40 r.step}` of {clip 80 r.name}"
  let some exit := recorded records "gate" "exit" | throw s!"exited {code} without recording its exit"
  unless exit == code do throw s!"exited {code}, recorded {exit}"
  let flag ← match recorded records "gate" "fail" with
    | some 0 => pure false
    | some 1 => pure true
    | _ => throw "no fail flag 0 or 1 recorded"
  if (recorded records "library" "build").isNone then throw "no record of the library build"
  if let some (n, v) := (gateBuilds records).find? fun b => ((decimal b.2).filter (· < 256)).isNone then
    throw s!"{clip 80 n}: a build status `{clip 20 v}` that is not an exit status"
  let names := ((records.filter fun r => r.step == "emit" || r.step == "expect").map (·.name)).eraseDups
  let rows := names.map fun n => (n, rowClass records n)
  for (n, c) in rows do
    if let .incomplete why := c then throw s!"row {n}: {why}"
  let checks := (records.filter (·.step == "check")).map (·.name)
  if let some r := records.find? (fun r => r.step == "check" && r.value != "failed") then
    throw s!"a check record `{clip 40 r.value}` of {clip 80 r.name}"
  -- A public CLI build is read by its recorded class, never by its exit status (exit 2 is both a
  -- limit and a tool failure, `Refusal.exitCode`).
  for r in records do
    if r.step == "cli" || r.step == "cli-limit" then
      match CliClass.parse r.value with
      | none => throw s!"{r.name}: an unknown CLI class `{clip 40 r.value}`"
      | some .toolFailure => throw s!"{r.name}: the CLI build failed with a tool failure"
      | some .timeout => throw s!"{r.name}: the CLI build did not finish"
      | some _ => pure ()
  let last := (records.filter (·.name != "gate")).getLast?
  let refusedByCli (r : Record) : Bool :=
    r.step == "cli" && match CliClass.parse r.value with
      | some (.refusal _) | some .replayDiffers => true
      | _ => false
  let stoppedByRefusal := match last with
    | some r =>
      if exit != 0 && ((r.step == "emit" && r.value == "19") || refusedByCli r) then some (r.name, s!"{r.step} {r.value}")
      else none
    | none => none
  let run : RowsRun := { runnable := (gateBuilds records).all (·.2 == "0"), exit, rows, checks, stoppedByRefusal }
  let runDiffers := records.any fun r => (r.step == "llvm" || r.step == "lcb") && r.value == "differs"
  if flag != (!checks.isEmpty || runDiffers) then
    throw s!"a fail flag {if flag then 1 else 0} with {checks.length} failed checks and {if runDiffers then "" else "no "}run that differs"
  if exit == 0 then
    unless run.runnable do throw "exited 0 after a build of the gate's own failed"
    if rows.isEmpty then throw "exited 0 with no row"
    if let some (n, _) := rows.find? (·.2 matches .unobserved) then throw s!"exited 0 with row {n} unobserved"
    unless !flag && run.differing.isEmpty && stoppedByRefusal.isNone do
      throw "exited 0 with a recorded failure"
  else if run.runnable && run.differing.isEmpty && checks.isEmpty && stoppedByRefusal.isNone then
    throw s!"exited {exit} with no failure of a check, a row or the compiler recorded"
  else if !run.runnable && !rows.isEmpty then
    throw "rows ran after a build of the gate's own failed"
  return run

/-- The rows field's part for a run stopped at the compiler's refusal of row `name`, shown by
`record` (`RowsRun.stoppedByRefusal`). -/
def rowsStopped (name record : String) : String :=
  s!"stopped at the compiler's refusal of row {name} ({record})"

/-- Whether a rows field meets a control's requirement: `pass`, or exactly one part, the stop at
the refusal of some row whose public CLI build has the required class (`rowsStopped`). -/
def RowsRequirement.met : RowsRequirement → String → Bool
  | .pass, rows => rows == "pass"
  | .stoppedBy cls, rows =>
    let pre := "FAIL (exit 1): stopped at the compiler's refusal of row "
    let post := s!" (cli {cls})"
    rows.startsWith pre && rows.endsWith post && (rows.splitOn "; ").length == 1 &&
      rows.length > pre.length + post.length

/-- One item of a `rows` signature: `differs ROW` or `check LABEL`. `, ` separates the items
(`signatureForm`), so a label's own `, ` is written `; ` (the dual-route harness's labels say
`got …, expected …`). -/
def signatureItem (kind name : String) : String := s!"{kind} {name.replace ", " "; "}"

/-- Reset the worktree `slot` to its commit and its `.lake` to the checkout's. -/
def resetSlot (x : Exec) (base slot : FilePath) : IO (Run × ToolClass) :=
  x.tool "runner:reset" (fun _ => toolClass) slot limits.1 60
    s!"git reset -q --hard HEAD && git clean -fdxq -e .lake && rsync -a --delete --exclude /wrong-compiler {quote (base / ".lake").toString}/ .lake/"

/-- The verdict of one mutant before its control requirement is applied (`runMutant`).

A kill is reported only on positive evidence (`Verdict.signature`), each produced by the check
itself through a structured channel: the seal's reported answer 1 (`answerClass`), the theorem
build's Lean errors in named theorems (`theoremKill`), the default build's in named declarations
(`fixtureKill`), the rows' records of rows that differ and of checks that failed (`readRows`).
A compile-time refusal is reported from the compiler's refusal record (a coded diagnostic, the
replay comparison's line, the emitter's reported 19). A witness that miscompiles is reported from
the observation of a program that ran (`programClass`) or a row's own records. A passing check is
read from its positive pass (the seal's answer 0, a build that exits 0, rows that exit 0 with
their records). Every other outcome is `INCOMPLETE`. -/
def measure (x : Exec) (base slot out : FilePath) (m : Mutant) : IO Verdict := do
  let logs := out / m.id
  IO.FS.createDirAll logs
  let (sealLimit, buildLimit, rowsLimit, cliLimit) := limits
  let unfinished (verdict : String) : Verdict :=
    { id := m.id, sealCheck := "?", build := "?", failing := [], errors := [], rows := "?",
      witness := "?", verdict }
  -- A tool failure or a timeout at any site: `INCOMPLETE`, before anything reads the tool's run.
  let incomplete (step : String) (cls : ToolClass) := unfinished s!"INCOMPLETE: {step}: {(cls.unfinished).getD "?"}"
  let (reset, resetClass) ← resetSlot x base slot
  if resetClass.unfinished.isSome then
    return unfinished s!"INCOMPLETE: the reset of the worktree: {(resetClass.unfinished).getD "?"}: {clip 200 (tailLines 1 reset.out)}"
  applyPatches slot m (← hostTarget slot)
  let (sealRun, sealClass) ← x.tool "runner:seal" answerClass slot sealLimit 60 "bash scripts/checks/stage_interfaces.sh"
  IO.FS.writeFile (logs / "seal.log") sealRun.out
  if sealClass.unfinished.isSome then return incomplete "seal" sealClass
  -- The seal answers 0 (the pinned files hold) or 1 (they changed); nothing else is its verdict.
  unless sealClass == .ok || sealClass == .answer 1 do
    return unfinished s!"INCOMPLETE: seal: an answer {repr sealClass} the seal never gives"
  let sealOk := sealClass == .ok
  -- The theorem build runs first, for every mutant: a kill is attributed to a theorem only when
  -- the modules of the headline theorems themselves stop building, at a theorem. A failure
  -- without a Lean error at a source position is the tool's (`lakeClass`).
  let (theorems, theoremClass) ← x.tool "runner:theorem-build" (fun _ => lakeClass) slot buildLimit 60 s!"lake build {theoremTargets}"
  IO.FS.writeFile (logs / "theorem-build.log") theorems.out
  if theoremClass.unfinished.isSome then return incomplete "theorem build" theoremClass
  let theoremOk := theoremClass == .ok
  -- The default targets add the fixtures; they run only when the theorems build.
  let (build, buildClass) ← if theoremOk then x.tool "runner:build" (fun _ => lakeClass) slot buildLimit 60 "lake build"
    else pure (theorems, theoremClass)
  IO.FS.writeFile (logs / "build.log") build.out
  if buildClass.unfinished.isSome then return incomplete "lake build" buildClass
  let (failing, errors) ← match ← parseBuild x base slot buildLimit build.out with
    | .ok parsed => pure parsed
    | .error why => return unfinished s!"INCOMPLETE: {why}"
  let buildOk := buildClass == .ok
  let errorTexts := (errors.take 6).map fun e => s!"{clip 160 e.text} [in: {e.decl}]"
  let verdictOf (rows witness verdict : String) : Verdict :=
    { id := m.id, sealCheck := if sealOk then "pass" else "FAIL"
      build := if buildOk then "pass"
        else s!"FAIL ({failing.length} modules; theorem build {if theoremOk then "passes" else "fails"})"
      failing, errors := errorTexts, rows, witness, verdict }
  let sealSignature := if sealOk then [] else ["seal: answer 1"]
  if !theoremOk then
    IO.FS.writeFile (logs / "witness.log") "not run"
    -- A control must build: its required verdict needs the steps below.
    if m.control.isSome then
      return verdictOf "not run (the theorem build fails)" "not run" "CONTROL FAILED: the theorem build fails"
    match theoremKill errors with
    | some decls =>
      return { verdictOf "not run (the theorem build fails)" "not run"
          (if sealOk then "killed: build" else "killed: seal + build") with
        signature := "; ".intercalate (sealSignature ++ [s!"build: {", ".intercalate decls}"]) }
    | none =>
      return verdictOf "not run (the theorem build fails)" "not run"
        s!"INCOMPLETE: no Lean error of the theorem build lies in a theorem's own range ({", ".intercalate ((declarations errors ["declaration", "command", "lint", "none"]).take 4)})"
  -- A control's required verdict is read only after every build passes: a failed default build
  -- stops it here, before the rows and the witnesses (`controlled` also refuses, on every path,
  -- a control verdict whose seal or build failed).
  if m.control.isSome && !buildOk then
    IO.FS.writeFile (logs / "witness.log") "not run"
    return verdictOf "not run (the default build fails)" "not run" "CONTROL FAILED: the default build fails"
  let fixtures ← if buildOk then pure none else match fixtureKill errors with
    | some decls => pure (some decls)
    | none => return verdictOf "?" "not run" "INCOMPLETE: no Lean error of the default build lies in a declaration's or command's range"
  -- The CLI the witnesses run. The theorem build has built it, so a failure here is a tool's.
  let (cli, cliClass) ← x.tool "runner:cli-build" (fun _ => toolClass) slot cliLimit 60 "lake build concrete"
  if cliClass.unfinished.isSome then
    return verdictOf "not run" "not run"
      s!"INCOMPLETE: lake build concrete after the theorem build passed: {(cliClass.unfinished).getD "?"}: {clip 200 (tailLines 1 cli.out)}"
  -- The registered rows, on the checkout's own manifest and `tests/`.
  let registeredRecords := logs / "rows-outcomes.tsv"
  if ← registeredRecords.pathExists then IO.FS.removeFile registeredRecords
  let (registered, rowsClass) ← x.tool "runner:rows" (fun _ => gateClass) slot rowsLimit 60 "bash scripts/checks/compiler/tests.sh rows"
    #[("CONCRETE_TEST_OUTCOMES", some registeredRecords.toString)]
  IO.FS.writeFile (logs / "rows.log") registered.out
  if rowsClass.unfinished.isSome then return incomplete "tests.sh rows" rowsClass
  let records ← match ← readRecords registeredRecords with
    | .ok records => pure records
    | .error why => return verdictOf "?" "not run" s!"INCOMPLETE: tests.sh rows: {why}"
  let rowsRun ← match readRows (if rowsClass == .ok then 0 else 1) records with
    | .ok run => pure run
    | .error why => return verdictOf "?" "not run" s!"INCOMPLETE: tests.sh rows {why}"
  -- Every build `tests.sh` makes before its rows (LCB's command line, the driver, each emitter's
  -- imports and elaboration) builds modules the default build has built.
  if buildOk && !rowsRun.runnable then
    return verdictOf "?" "not run"
      s!"INCOMPLETE: a build of tests.sh's own failed after the default build passed ({", ".intercalate (failedGateBuilds records)})"
  -- Before its rows, `tests.sh` builds its own (`gateBuilds`), among them the full-import
  -- emitter's imports, the library root `Concrete` with the `Concrete.Certificate` fixtures: when
  -- one fails, no row runs, so the rows neither pass nor stop the mutant; the field names them.
  let rowDiffers := rowsRun.differing
  let rowChecksFail := rowsRun.runnable && (!rowsRun.checks.isEmpty || !rowDiffers.isEmpty)
  let rowsVerdict :=
    if !rowsRun.runnable then s!"not run (builds of tests.sh's own failed: {", ".intercalate (failedGateBuilds records)})"
    else if rowsRun.exit == 0 then "pass"
    else
      let parts := (if rowDiffers.isEmpty then [] else [s!"rows differ: {", ".intercalate rowDiffers}"]) ++
        (if rowsRun.checks.isEmpty then [] else [s!"checks failed: {", ".intercalate rowsRun.checks}"]) ++
        (match rowsRun.stoppedByRefusal with
         | some (n, record) => [rowsStopped n record]
         | none => [])
      s!"FAIL (exit {rowsRun.exit}): {"; ".intercalate parts}"
  -- A registered row the mutant refuses to build is that effect, not a check that stops it.
  let mut effects : List (Effect × String × String) := match rowsRun.stoppedByRefusal with
    | some (n, record) => [(.refuses, s!"registered row {n}", s!"{record}: {clip 200 (tailLines 3 (registered.out.splitOn "\nBounded runs:").head!)}")]
    | none => []
  -- The witnesses, after the registered rows.
  writeWitnesses slot m
  let mut unobserved : List String := []
  -- The CLI witnesses whose own build the replay comparison refused (`CliClass.replayDiffers`).
  let mut replayed : List String := []
  let rowWitnesses := m.witnesses.filterMap fun | .row n .. => some n | .cli .. => none
  if !rowWitnesses.isEmpty then
    if rowsRun.runnable then
      -- `tests.sh` stops at a row whose emit fails, so the rows after it are not begun: each pass
      -- runs the rows no earlier pass began, and must begin at least one.
      let mut pending := rowWitnesses
      let mut passes := 0
      while !pending.isEmpty do
        passes := passes + 1
        let suffix := if passes == 1 then "" else s!"-{passes}"
        writeWitnessManifest slot m pending
        let witnessRecords := logs / s!"witness-rows{suffix}-outcomes.tsv"
        if ← witnessRecords.pathExists then IO.FS.removeFile witnessRecords
        let (pass, passClass) ← x.tool "runner:witness-rows" (fun _ => gateClass) slot rowsLimit 60 "bash scripts/checks/compiler/tests.sh rows"
          #[("CONCRETE_TEST_MANIFEST", some witnessManifest), ("CONCRETE_TEST_MANIFEST_SKIP_CONTROLS", some "1"),
            ("CONCRETE_TEST_OUTCOMES", some witnessRecords.toString)]
        IO.FS.writeFile (logs / s!"witness-rows{suffix}.log") pass.out
        if passClass.unfinished.isSome then return incomplete "tests.sh rows (witness pass)" passClass
        let records ← match ← readRecords witnessRecords with
          | .ok records => pure records
          | .error why => return verdictOf rowsVerdict "not run" s!"INCOMPLETE: the witness pass: {why}"
        let witnessRun ← match readRows (if passClass == .ok then 0 else 1) records with
          | .ok run => pure run
          | .error why => return verdictOf rowsVerdict "not run" s!"INCOMPLETE: the witness pass {why}"
        let (begun, rest) := pending.partition fun n => witnessRun.rows.any (·.1 == s!"wc_{n}")
        if begun.isEmpty then
          return verdictOf rowsVerdict "not run"
            s!"INCOMPLETE: the witness pass recorded no witness row (exit {witnessRun.exit})"
        for name in begun do
          let failLine := ((lines pass.out).filter (·.startsWith s!"FAIL wc_{name} ")).headD ""
          match rowClass records s!"wc_{name}" with
          | .ok => pure ()
          | .refused =>
            effects := effects ++ [(.refuses, name, s!"row {name}: {clip 200 (tailLines 3 (pass.out.splitOn "\nBounded runs:").head!)}")]
          | .differs => effects := effects ++ [(.miscompiles, name, s!"row {name}: {clip 200 failLine}")]
          | .incomplete why => return verdictOf rowsVerdict "?" s!"INCOMPLETE: witness row {name}: {why}"
          | .unobserved => unobserved := unobserved ++ [name]
        pending := rest
    else
      match ← emitterRows x slot m with
      | .error why => return verdictOf rowsVerdict "?" s!"INCOMPLETE: {why}"
      | .ok failures =>
        effects := effects ++ failures.map fun (c, n, l) => (if c matches .refused then .refuses else .miscompiles, n, l)
  for w in m.witnesses do
    if let .cli name _ expected := w then
      let (observed, replayRefused) ← match ← observeCli x slot name cliLimit with
        | .ok observed => pure observed
        | .error why => return verdictOf rowsVerdict "?" s!"INCOMPLETE: {why}"
      if replayRefused then replayed := replayed ++ [name]
      if observed != expected then
        effects := effects ++ [(cliEffect observed expected, name, s!"{name}: {observed} (pristine: {expected})")]
  let witnessText :=
    if effects.isEmpty && unobserved.isEmpty then "same"
    else "; ".intercalate (effects.map (·.2.2) ++ unobserved.map (s!"row {·}: unobserved"))
  IO.FS.writeFile (logs / "witness.log") witnessText
  let stops := (if sealOk then [] else ["seal"]) ++ (if buildOk then [] else ["fixtures"]) ++
    (if rowChecksFail then ["rows"] else [])
  let signature := "; ".intercalate (sealSignature ++
    (match fixtures with | some decls => [s!"fixtures: {", ".intercalate decls}"] | none => []) ++
    (if rowChecksFail then
      [s!"rows: {", ".intercalate (rowDiffers.map (signatureItem "differs") ++ rowsRun.checks.map (signatureItem "check"))}"]
     else []))
  let named (kind : Effect) := effects.filter (·.1 == kind)
  let reasons := ((named .refuses).map (refusalReason ·.2.2)).eraseDups
  let others := if stops.isEmpty then "; no registered check fails" else s!"; also failing: {", ".intercalate stops}"
  let verdict :=
    if m.id == "pristine" then
      if sealOk && buildOk && rowsRun.exit == 0 && effects.isEmpty && unobserved.isEmpty then "control ok"
      else "CONTROL FAILED"
    else if !(named .miscompiles).isEmpty then
      if stops.isEmpty then "SURVIVOR: miscompiles" else s!"killed: {" + ".intercalate stops} (witness: miscompiles)"
    -- Refusing a program the pristine compiler accepts is reported as such, never as a kill:
    -- the checks that also fail are named after it.
    else if !(named .refuses).isEmpty then s!"REFUSES A VALID PROGRAM ({", ".intercalate reasons}){others}"
    else if !unobserved.isEmpty then s!"INCOMPLETE: witness rows unobserved ({", ".intercalate unobserved})"
    else if stops.isEmpty then "not stopped (no witness change)"
    else s!"killed: {" + ".intercalate stops} (no witness change)"
  return { verdictOf rowsVerdict witnessText verdict with
    signature := if verdict.startsWith "killed: " then signature else "-"
    observed := effects.map fun (_, w, text) => { witness := w, text, replayRefused := replayed.contains w } }

/-- Whether a verdict is final: a measured result, not a run that did not finish, a harness error
or a failed control. -/
def final (verdict : String) : Bool :=
  !verdict.startsWith "INCOMPLETE" && !verdict.startsWith "HARNESS ERROR" &&
    !verdict.startsWith "CONTROL FAILED"

/-- Whether a verdict shows a control's evidence (`Control.evidence`) from the named witness's own
observation (`Evidence`): its text, or the structured class of its own build's refusal; with no
evidence, that no witness changed. -/
def evidenced (v : Verdict) : Option (String × Evidence) → Bool
  | none => v.witness == "same" && v.observed.isEmpty
  | some (witness, .observed text) =>
    v.observed.any fun o => o.witness == witness && (o.text.splitOn text).length > 1
  | some (witness, .replayRefused) => v.observed.any fun o => o.witness == witness && o.replayRefused

/-- A control's requirement, on every verdict `measure` returns. A final verdict must have passed
the seal and every build, have its rows field meet the control's rows requirement
(`RowsRequirement.met`) and have the control's required prefix, or it is `CONTROL FAILED` (the
run then exits 2). A verdict that meets all of these without the required evidence from its named
witness's own run (`evidenced`: for C2, a registered row refused by the replay comparison while
its witness `chain` is refused by another check) has no positive evidence that the control's plant
was seen where it must be: `INCOMPLETE` (the run then exits 2 too), never a pass. A control's
verdict is never a kill. -/
def controlled (m : Mutant) (v : Verdict) : Verdict :=
  match m.control with
  | some c =>
    if !final v.verdict then v
    else if !(v.sealCheck == "pass" && v.build == "pass" && c.rows.met v.rows && v.verdict.startsWith c.verdict) then
      { v with verdict := s!"CONTROL FAILED: {v.verdict}" }
    else if !evidenced v c.evidence then
      { v with verdict := s!"INCOMPLETE: the control's evidence is not its witness's own observation: {v.verdict}" }
    else v
  | none => v

def runMutant (x : Exec) (base slot out : FilePath) (m : Mutant) : IO Verdict :=
  return controlled m (← measure x base slot out m)


/-! ## The planted bugs of the enumeration (ROADMAP R-0756)

The exhaustive harness (`ConcreteChecks/Exhaustive/Harness.lean`) compares the images of every
enumerated program with the specification's answer. Each plant is one bug and one named program of the
enumeration that shows it, run by the harness's `run` subcommand on the shard that holds that case
alone. -/

/-- Where a bug is planted: the one part of the case's log line that it changes. -/
inductive PlantSide where
  /-- The observation of the LLVM image, and nothing else. -/
  | llvm
  /-- The observation of the LCB image, and nothing else. -/
  | lcb
  /-- The specification's answer, and nothing else. -/
  | specification
  deriving BEq

/-- A planted bug and the program of the enumeration that shows it: case `case` of the `cases` cases
of the space `--tokens tokens`, on `route`, whose text is `program`. The text is compared with the
text the harness ran (`Plant.verdict`), so a renumbered enumeration fails here instead of running
another program. An image's observation is written as `CaseLine` holds it. -/
structure Plant where
  mutant : Mutant
  side : PlantSide
  tokens : Nat
  cases : Nat
  case : Nat
  route : String
  program : String
  /-- The specification's answer without the bug. -/
  answer : String
  /-- What both images do without the bug. -/
  image : String
  /-- What the planted part reads with the bug: the image's observation, or the answer. -/
  wrong : String

/-- The evaluator's addition traps on `127 + 1`, as if the sum crossed a signed bound. The second patch
keeps the proof of `add_ok` (a successful addition is the sum), which stays true, so the evaluator's
own module builds. No compiler stage runs the evaluator; the source-to-Core simulation
(`Concrete/SourcePreparationProof.lean`) is proved against it and no longer builds, so `lake build`
refuses this bug too. The harness does not import that proof, and refuses to build if it does. -/
def evaluatorBug : Mutant :=
  { id := "X1-evaluator-traps-at-128", stage := "specification", intent := "planted: the source evaluator's addition traps on 127 + 1"
    patches := [
      ⟨"ConcreteSpec/Spec/Slice0SourceSemantics.lean", "  match checkedAdd .u8 a b with\n",
        "  match (if a = 127 ∧ b = 1 then .trap .arithmeticOverflow else checkedAdd .u8 a b) with\n"⟩,
      ⟨"ConcreteSpec/Spec/Slice0SmallStep.lean",
        "  by_cases range : IntTy.u8.inRange (a + b)\n  · simp [add, checkedAdd, range] at h\n",
        "  by_cases range : IntTy.u8.inRange (a + b)\n  · by_cases top : a = 127 ∧ b = 1 <;> simp [add, checkedAdd, range, top] at h\n"⟩]
    expected := "the exhaustive harness; the source-to-Core simulation" }

/-- The catalogue's mutant `id` (`--check` refuses an id the catalogue lacks: it has no patch). -/
def catalogued (id : String) : Mutant :=
  (mutants.find? (·.id == id)).getD { id, stage := "", intent := "", patches := [], expected := "" }

/-- The SHA-256 of no bytes: the digest of an output an image did not write. -/
def noOutput : String := "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"

/-- The specification's answer for an overflow trap at `site`, whose `+` is at `column` of line 2. -/
def overflowAt (column site : Nat) : String :=
  s!"trap 134 {s!"concrete: trap: overflow at main.con:2:{column} (site {site})\n".quote}"

/-- One bug in each backend and one in the specification's evaluator. With V6 the LLVM image prints the
trap line of site 1 (`…:2:18 (site 1)`) instead of site 2's (`…:2:22 (site 2)`); with N7 the LCB image
prints `concrete: runtime: invalid result word` and aborts instead of exiting 255; with the evaluator's
bug the specification answers an overflow instead of exit 128. This runner has no SHA-256, so those
three stderr lines are given by their digests (of the line with its newline). In the catalogue V6 is
stopped by the build of the private lemma `follow_result` of `Concrete.Backend.LLVMDetermines` (since #374) and by the
registered row `source_twelve_site_last_trap`; neither the harness nor the CLI imports that module, so the
plant still builds both. Its shortest witness traps at slot 2, so it has three additions. -/
def plants : List Plant := [
  { mutant := catalogued "V6-llvm-trap-word-saturates", side := .llvm
    tokens := 17, cases := 60556, case := 37700, route := "unchecked"
    program := "fn main ( ) -> u8 {\n    return 0 + 0 + 1 + 255 ;\n}\n"
    answer := overflowAt 22 2
    image := s!"exited:134:{noOutput}:27a1c7e82cc792d8a64817bed159c2fb6c070f070846eac54bb10c185e72dfce"
    wrong := s!"exited:134:{noOutput}:dc040a3a9d40c48b28b4f6c72f74a47343f600c2e1b2262589d588c9bf64d8de" },
  { mutant := catalogued "N7-runtime-exit-threshold-255", side := .lcb
    tokens := 14, cases := 724, case := 6, route := "checked"
    program := "fn main ( ) -> u8 {\n    return 255 ;\n}\n"
    answer := "exit 255"
    image := s!"exited:255:{noOutput}:{noOutput}"
    wrong := s!"signaled:6:{noOutput}:44e474d280b8cb4bc0795e2cd1a0143cd6b7ee4a2b5401af17bdb391da7c5cbe" },
  { mutant := evaluatorBug, side := .specification
    tokens := 14, cases := 724, case := 48, route := "checked"
    program := "fn main ( ) -> u8 {\n    return 127 + 1 ;\n}\n"
    answer := "exit 128"
    image := s!"exited:128:{noOutput}:{noOutput}"
    wrong := overflowAt 16 0 }]

/-- One run of the harness on a shard of one case: its exit status and the case line of its log. -/
structure CaseLine where
  exit : Nat
  verdict : String
  /-- The specification's answer. -/
  answer : String
  /-- The build's observation. -/
  build : String
  /-- The two images' observations, `CLASS:VALUE:STDOUT:STDERR` (the harness's `RunTrace` without its
  raw wait status); `-` when the case ran none. In a trace `validTrace` accepts, the wait status of an
  exited or signaled image says besides only whether the signal dumped core, the host's choice; a
  `held-open` image may have any terminal wait status, and no plant expects that class. -/
  llvm : String
  lcb : String
  /-- The program, as the harness quotes it; a `pass` line has none. -/
  program : Option String
  deriving BEq, Repr

/-- Read the log of a shard that holds the case of `p` alone, from a run that exited `exit`: the
observation's trace as the line records it, which `validTrace` checks, and the line. -/
def Plant.read (p : Plant) (exit : Nat) (log : String) : Except String (String × CaseLine) := do
  let [line] := (lines log).filter fun l => !l.isEmpty && !l.startsWith "#"
    | throw "the shard's log does not hold exactly one case line"
  let id :: _ :: route :: verdict :: _ :: answer :: trace :: rest := line.splitOn "\t"
    | throw s!"malformed case line {clip 200 line}"
  unless id == toString p.case && route == p.route do
    throw s!"the line is of case {id} on the {route} route, not {p.case} on the {p.route} route"
  let parts := trace.splitOn " "
  let image (backend : String) : String :=
    match (parts.filter (·.startsWith s!"{backend}=")).map fun t => (t.drop (backend.length + 1)).toString.splitOn ":" with
    | [[cls, value, _, out, err]] => s!"{cls}:{value}:{out}:{err}"
    | _ => "-"
  let build := parts.filter fun t => !(t.startsWith "llvm=" || t.startsWith "lcb=")
  return (trace, { exit, verdict, answer, build := " ".intercalate build, llvm := image "llvm", lcb := image "lcb", program := rest[1]? })

/-- The run of the plant's case without the bug, whose build is observed as `build`. -/
def Plant.passing (p : Plant) (build : String) : CaseLine :=
  { exit := 0, verdict := "pass", answer := p.answer, build, llvm := p.image, lcb := p.image, program := none }

/-- The run of the plant's case with the bug: `passing` with the planted part wrong as the plant states,
so a mismatch of the named program. -/
def Plant.failing (p : Plant) (build : String) : CaseLine :=
  let l := { p.passing build with exit := 1, verdict := "MISMATCH", program := some p.program.quote }
  match p.side with
  | .llvm => { l with llvm := p.wrong }
  | .lcb => { l with lcb := p.wrong }
  | .specification => { l with answer := p.wrong }

/-- The verdict of a plant, from the harness's runs of its case before and after the patch: `CAUGHT` only
when they are exactly the stated passing run and, with the same observation of the build, the stated
failing one. A case that did not finish says nothing (`INCOMPLETE`). -/
def Plant.verdict (p : Plant) (before after : CaseLine) : String :=
  let unfinished (l : CaseLine) : Bool := l.verdict == "TIMEOUT" || l.verdict == "INFRA"
  if unfinished before || unfinished after then
    s!"INCOMPLETE: the case is {before.verdict} before the patch and {after.verdict} after it"
  else if before != p.passing before.build then
    s!"NOT CAUGHT: the run before the patch is not the stated pass: {repr before}"
  else if after != p.failing before.build then
    s!"NOT CAUGHT: the run after the patch is not the stated mismatch: {repr after}"
  else "CAUGHT"

/-- Build what the harness runs: the harness, and for a compiler bug both builders; a bug in the
specification leaves the checkout's builders in place, as no compiler stage runs the evaluator. -/
def Plant.build (p : Plant) : String :=
  let harness := "lake build ConcreteChecks.Exhaustive.Harness"
  if p.side == .specification then harness
  else s!"{harness} concrete && lake env lean --run scripts/checks/compiler/slice0_exhaustive.lean prepare"

/-- Why the harness of the workspace `cwd` does not accept the observations `traces` as ones its log may
record, if it does not: its own validation (`ObservationTrace.parse?`), run as its `trace` subcommand on
the new file `file`, because this runner imports only Lean's core. It refuses, among others, a raw wait
status that does not give the recorded ending. -/
def validTrace (x : Exec) (cwd file : FilePath) (traces : List String) : IO (Option String) := do
  IO.FS.writeFile file (String.join (traces.map (· ++ "\n")))
  let (ran, class_) ← x.tool "runner:enumeration-trace" answerClass cwd limits.1 60
    "lake env lean --run scripts/checks/compiler/slice0_exhaustive.lean trace \"$WC_TRACE\""
    #[("WC_TRACE", some file.toString)]
  return match class_ with
    | .ok => none
    | .answer _ => some s!"the harness refuses the recorded observation: {clip 300 ran.out}"
    | c => some s!"the trace validation: {c.unfinished.getD "no answer"}"

/-- Run one plant in the worktree `slot`, keeping the logs under `out`. The checkout's builders are
built first, so the case before the patch and the case after it differ by the patch alone. -/
def runPlant (x : Exec) (base slot out : FilePath) (p : Plant) : IO String := do
  let dir := out / p.mutant.id
  if ← dir.pathExists then IO.FS.removeDirAll dir
  IO.FS.createDirAll dir
  let step (phase build : String) : IO (Except String CaseLine) := do
    let (built, class_) ← x.tool "runner:enumeration-build" (fun _ => lakeClass) slot limits.2.1 60 build
    IO.FS.writeFile (dir / s!"{phase}-build.log") built.out
    if class_ != .ok then
      return .error s!"the build {phase} the patch: {class_.unfinished.getD "a Lean error in the sources"}"
    let log := dir / phase
    let (ran, class_) ← x.tool "runner:enumeration-case" (fun _ => gateClass) slot limits.2.2.2 60
      (s!"lake env lean --run scripts/checks/compiler/slice0_exhaustive.lean run --tokens {p.tokens} " ++
        s!"--shard {p.case}/{p.cases} --jobs 1 --log \"$WC_LOG\"") #[("WC_LOG", some log.toString)]
    IO.FS.writeFile (dir / s!"{phase}-run.log") ran.out
    let exit ← match class_ with
      | .ok => pure 0
      | .answer n => pure n
      | c => return .error s!"the case {phase} the patch: {c.unfinished.getD "no status"}"
    let file := log / s!"shard-{p.case}-of-{p.cases}.tsv"
    unless ← file.pathExists do return .error s!"the case {phase} the patch: no shard log"
    let (trace, line) ← match p.read exit (← IO.FS.readFile file) with
      | .ok read => pure read
      | .error why => return .error s!"the case {phase} the patch: {why}"
    if let some why ← validTrace x slot (dir / s!"{phase}-trace") [trace] then
      return .error s!"the case {phase} the patch: {why}"
    return .ok line
  let (_, reset) ← resetSlot x base slot
  if let some why := reset.unfinished then return s!"INCOMPLETE: the reset of the worktree: {why}"
  let builders := { p with side := .llvm }.build
  match ← step "before" builders with
  | .error why => return s!"INCOMPLETE: {why}"
  | .ok before =>
    applyPatches slot p.mutant (← hostTarget slot)
    match ← step "after" p.build with
    | .error why => return s!"INCOMPLETE: {why}"
    | .ok after => return p.verdict before after

/-- What a result row was measured with: the commit and tree of the checkout (`HEAD`), the host
target (`hostTarget`) and the SHA-256 of the tool identity (`toolIdentity`). -/
structure Key where
  commit : String
  tree : String
  host : String
  tools : String
  deriving BEq

def resultsHeader : String :=
  "id\tverdict\tcommit\ttree\thost\ttools\tseal\tbuild\tfailing modules\tfirst errors [enclosing declaration]\trows\twitness\tsignature\n"

/-- A TSV field: tabs and newlines replaced, and `-` for an empty field, so every field of a
complete row is non-empty. -/
def tsvField (s : String) : String :=
  let s := (s.replace "\t" " ").replace "\n" " | "
  if s.trimAscii.isEmpty then "-" else s

def tsvRow (key : Key) (v : Verdict) : String :=
  "\t".intercalate ([v.id, v.verdict, key.commit, key.tree, key.host, key.tools, v.sealCheck, v.build,
    ", ".intercalate v.failing, " || ".intercalate v.errors, v.rows, v.witness, v.signature].map tsvField) ++ "\n"

def lowerHex (n : Nat) (s : String) : Bool :=
  s.length == n && s.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')

/-- Whether `verdict` has one of the forms the runner writes (`measure`, `controlled`, `worker`):
a whole verdict for the fixed ones, the first words followed by their detail for the others. -/
def verdictForm (verdict : String) : Bool :=
  ["control ok", "CONTROL FAILED", "SURVIVOR: miscompiles", "not stopped (no witness change)",
    "HARNESS ERROR"].contains verdict ||
  ["CONTROL FAILED: ", "killed: ", "REFUSES A VALID PROGRAM (", "INCOMPLETE: ",
    "HARNESS ERROR: "].any fun (w : String) => verdict.startsWith w && verdict.length > w.length

/-- Whether `signature` is the form `measure` gives the verdict `verdict`: `-` unless it is a kill;
for a kill, one part per check the verdict names, in its order, and no other: `seal: answer 1`
for `seal`, `build: theorem NAME, …` for `build` (alone or after `seal`, with no witness note),
`fixtures: DECLARATION, …` for `fixtures`, `rows: differs ROW, check LABEL, …` for `rows` (each
item `differs` or `check`), each part after the first introduced by `; `; the checks are `seal`,
`fixtures`, `rows` in that order (or `seal`, `build`), each at most once, and a kill other than by
the build ends with its witness note. A part whose text holds another part's start (`; rows: `)
is refused: the row cannot be read back unambiguously. -/
def signatureForm (verdict signature : String) : Bool :=
  if !verdict.startsWith "killed: " then signature == "-" else
  let rest := (verdict.drop 8).toString
  let (named, note) := match rest.splitOn " (" with
    | [n] => (n, none)
    | [n, w] => (n, some w)
    | _ => ("", none)
  let stops := named.splitOn " + "
  let shapeOk := match note with
    | none => stops == ["build"] || stops == ["seal", "build"]
    | some w => (w == "witness: miscompiles)" || w == "no witness change)") &&
      !stops.isEmpty && stops.eraseDups == stops &&
      stops.all (["seal", "fixtures", "rows"].contains ·) &&
      ["seal", "fixtures", "rows"].filter stops.contains == stops
  let prefixOf (stop : String) : String :=
    match stop with
    | "seal" => "seal: answer 1"
    | "build" => "build: theorem "
    | "fixtures" => "fixtures: "
    | _ => "rows: "
  -- A body never holds another part's start (`; rows: `, …): a row naming one is refused.
  let bodyOk (stop body : String) : Bool :=
    ["seal", "build", "fixtures", "rows"].all (fun s => (body.splitOn ("; " ++ prefixOf s)).length == 1) &&
    match stop with
    | "seal" => body.isEmpty
    | "rows" => !body.isEmpty && (body.splitOn ", ").all fun i => i.startsWith "differs " || i.startsWith "check "
    | _ => !body.isEmpty
  -- Each part runs up to the next part's `; PREFIX`.
  let rec parts : List String → String → Bool
    | [], rem => rem.isEmpty
    | [stop], rem => rem.startsWith (prefixOf stop) && bodyOk stop (rem.drop (prefixOf stop).length).toString
    | stop :: next :: more, rem =>
      let sep := "; " ++ prefixOf next
      match ((rem.drop (prefixOf stop).length).toString).splitOn sep with
      | body :: after :: tail =>
        rem.startsWith (prefixOf stop) && bodyOk stop body &&
          parts (next :: more) (prefixOf next ++ sep.intercalate (after :: tail))
      | _ => false
  shapeOk && parts stops signature

/-- A result row read back, as its verdict and key. A row is refused unless it has exactly the
header's thirteen fields, every one non-empty, a registered mutant id, a verdict of a form the
runner writes (`verdictForm`), a 40-digit lowercase hexadecimal commit and tree (SHA-1 object
names), a known host, a 64-digit tool identity, a seal field `pass`, `FAIL` or `?`, a build field
`pass`, `FAIL (…)` or `?`, and a signature of the form the verdict gives (`signatureForm`: `-`
exactly when the verdict is not a kill). The module
and error fields are kept as written, one entry each; the witnesses' own observations
(`Verdict.observed`) are not kept, so a row never meets a control's requirement (`reusable`). -/
def parseResult (line : String) : Except String (Verdict × Key) := do
  let fields := line.splitOn "\t"
  let [id, verdict, commit, tree, host, tools, sealCheck, build, failing, errors, rows, witness, signature] := fields
    | throw s!"{fields.length} fields, not 13"
  if fields.any (·.isEmpty) then throw "an empty field"
  unless mutants.any (·.id == id) do throw s!"unknown mutant `{clip 40 id}`"
  unless verdictForm verdict do throw s!"unknown verdict `{clip 40 verdict}`"
  unless lowerHex 40 commit && lowerHex 40 tree do throw "a malformed commit or tree"
  unless hosts.contains host do throw s!"unknown host `{clip 40 host}`"
  unless lowerHex 64 tools do throw "a malformed tool identity"
  unless ["pass", "FAIL", "?"].contains sealCheck do throw s!"a malformed seal field `{clip 40 sealCheck}`"
  unless build == "pass" || build == "?" || (build.startsWith "FAIL (" && build.endsWith ")") do
    throw s!"a malformed build field `{clip 40 build}`"
  unless signatureForm verdict signature do
    throw s!"a signature `{clip 40 signature}` with the verdict `{clip 40 verdict}`"
  return ({ id, verdict, sealCheck, build, failing := [failing], errors := [errors], rows, witness, signature },
    ⟨commit, tree, host, tools⟩)

/-- Whether `--resume` may keep a mutant's latest result row: not a control (a control's evidence
is its witnesses' own observations, which a row does not keep, so every control is rerun),
measured with the whole current key (commit, tree, host and tool identity), and final. -/
def reusable (key : Key) (m : Mutant) (row : Verdict × Key) : Bool :=
  m.control.isNone && row.2 == key && final row.1.verdict

/-- The results recorded so far: refused (an error) if the header differs, if the file does not
end with a newline (an interrupted append leaves a truncated last row) or if any row is
malformed (`parseResult`). -/
def readResults (table : FilePath) : IO (List (Verdict × Key)) := do
  let text ← IO.FS.readFile table
  let refuse {α : Type} (why : String) : IO α :=
    throw (IO.userError s!"{table}: {why}; move it away first (results.tsv is never rewritten)")
  unless text.startsWith resultsHeader do return ← refuse "another header"
  unless text.endsWith "\n" do return ← refuse "the last row is truncated"
  let rows := ((text.drop resultsHeader.length).toString.splitOn "\n").dropLast
  rows.mapM fun l => match parseResult l with
    | .ok row => pure row
    | .error why => refuse s!"malformed row ({why}): {clip 80 l}"

/-- The tools a run uses, beyond the tree: the host kernel and machine, the resolved paths of
the shell tools, Lean and Lake, every `CONCRETE_*` and `SLICE0_*` variable of the environment
(the dev shell's C toolchain `CONCRETE_SLICE0_*`; the public CLI's inputs `CONCRETE_NATIVE_TARGET`
and `CONCRETE_NATIVE_POLICY`, the only variables `Main.lean` and the compiler read; the gates'
`SLICE0_GATE_MEM_GB`), the SHA-256 of the native tool policy file
`CONCRETE_NATIVE_POLICY` names, and Lean's version. Nix store paths name their contents, so a host
with other tools gets another identity. -/
def toolIdentity (base : FilePath) (env : Array (String × Option String) := #[]) : IO String := do
  let r ← sh base (env := env) ("uname -srm; for t in bash python3 git lean lake clang cc ld as; do " ++
    "p=$(command -v \"$t\" || true); printf '%s %s\\n' \"$t\" \"${p:+$(readlink -f \"$p\")}\"; done; " ++
    "env | LC_ALL=C grep -E '^(CONCRETE_|SLICE0_)' | LC_ALL=C sort; " ++
    "if [ -n \"${CONCRETE_NATIVE_POLICY:-}\" ]; then h=$(sha256sum < \"$CONCRETE_NATIVE_POLICY\") || exit 1; " ++
    "printf 'policy %s\\n' \"${h%% *}\"; fi; " ++
    "lean --version")
  if r.code != some 0 then throw (IO.userError s!"the tool identity failed\n{r.out}")
  return r.out

/-! ## Controls of the runner's rules

Checked when this file elaborates (every run and `--check`): each case changes one input of one
rule and expects the rule's answer to change with it. -/

namespace Controls

def c2 : Mutant := (mutants.find? (·.id == "C2-replay-differs")).getD (mutants.headD
  { id := "?", stage := "", intent := "", patches := [], expected := "" })

/-! ### Dispatch, through the wrapper

`measure` runs with a fake process layer (`fake`): the wrapper `Exec.tool`, its classifiers and
the whole dispatch of `measure` are the real ones; only the processes are replaced. Every call
reaches the fake through the wrapper and is recorded with its site. The probes are the pristine
control's witnesses (CLI and row witnesses both) with no patches, in an empty worktree whose
manifest has no row. -/

/-- How the fake processes end: the seal's answer; the theorem build's and the default build's
runs; the status `tests.sh` records for the build of the full-import emitter's imports, the library
root `Concrete` (not 0: its fixtures fail, no row runs); the registered rows' records of the fake row
`fake_row`'s two runs, extra records, the `fail` flag and the exit status (by default 0, or 1 when
that build fails); the class of
the public CLI build at which the registered rows stop (`tests.sh rows` then exits 1 after
recording it), if they stop, and their output; the witness rows the compiler refuses, at the first of
which a witness pass stops; the CLI witnesses' build (a failed one publishes nothing) and the
outcome the watchdog reports for each witness program (`programClass`); and the narrow emitter's
run of a witness row, which reports its status as its answer when `emitterAnswers`
(`Concrete.CheckAnswer`). -/
structure Script where
  sealAnswer : Option String := some "0\n"
  sealRun : Run := ⟨.exited 0, ""⟩
  theorems : Run := ⟨.exited 0, ""⟩
  build : Run := ⟨.exited 0, ""⟩
  fullImports : Nat := 0
  rowRuns : String × String := ("ok", "ok")
  rowsExtra : List Record := []
  rowsFail : Nat := 0
  rowsExit : Option Nat := none
  rowsStop : Option String := none
  rowsOut : String := ""
  witnessRefused : List String := []
  cliWitness : Run := ⟨.exited 0, ""⟩
  witnessAnswer : Option String := some "exit 0\n"
  emitterRun : Run := ⟨.exited 0, ""⟩
  emitterAnswers : Bool := true
  /-- The exhaustive harness's first run and its later ones: exit status, log file name and log. -/
  caseBefore : UInt32 × String × String := (0, "", "")
  caseAfter : UInt32 × String × String := (0, "", "")

/-- A Lean error at a source position (`lakeClass` reads it as the sources' own failure). -/
def sourceError : Run := ⟨.exited 1, "error: Concrete/Probe.lean:1:1: unknown identifier 'probe'\nerror: build failed"⟩

/-- A Lake failure without a source error (`lakeClass` reads it as the tool's). -/
def lakeFailure : Run := ⟨.exited 1, "error: could not resolve the workspace\nerror: build failed"⟩

/-- Lake against a missing workspace, as Lake 4.35 prints it (`FaultKind.lake`): exit 1, no source
error, no answer. -/
def lakeMissingWorkspace : Run :=
  ⟨.exited 1, "error: [root]: no configuration file with a supported extension:\n/tmp/empty/lakefile.lean\n/tmp/empty/lakefile.toml"⟩

/-- Lean resolving an import from a search path without the module, as Lean 4.35 prints it: at a
source position, but not the sources' error (`resolutionError`). -/
def missingModule : Run :=
  ⟨.exited 1, "Run.lean:1:0: error: unknown module prefix 'Emitter'\n\nNo directory 'Emitter' or file 'Emitter.olean' in the search path entries:\n/lib/lean"⟩

/-- A check helper whose `IO` threw (`Concrete.CheckAnswer.check`: an unreadable policy file, say):
Lean's runtime exits 1 and nothing is reported. -/
def helperException : Run :=
  ⟨.exited 1, "uncaught exception: no such file or directory (error code: 2)\n  file: /missing/policy.toml"⟩

/-- The marker the fake's `lakeFault` puts before a script (`FaultKind.lake`). -/
def lakeFaultMark : String := "fake lake fault\n"

def envOf (env : Array (String × Option String)) (k : String) : Option String :=
  (env.find? (·.1 == k)).bind (·.2)

/-- The records of a row that the rows ran: its emit, native build and two runs. -/
def rowRecords (id : String) (runs : String × String := ("ok", "ok")) : String :=
  s!"{id}\texpect\truns\n{id}\temit\t0\n{id}\tbuild\t0\n{id}\tllvm\t{runs.1}\n{id}\tlcb\t{runs.2}\n"

/-- The fake processes: `tests.sh rows` writes the records of a run of `fake_row` and every row of
its manifest (`CONCRETE_TEST_MANIFEST`), or of a run stopped by the build of the library root; a CLI build
publishes both executables; the watchdog reports each program's run as `witnessAnswer`. -/
def fake (script : Script) (calls : IO.Ref (List String)) (site : String) (cwd : FilePath) (_ _ : Nat)
    (text : String) (env : Array (String × Option String)) : IO Run := do
  calls.modify (· ++ [site])
  if text.startsWith lakeFaultMark then return lakeMissingWorkspace
  let answer (a : Option String) : IO Unit := do
    let some path := envOf env "BOUNDED_ANSWER" | throw (IO.userError "fake: no answer file")
    if let some a := a then IO.FS.writeFile path a
  match site with
  | "runner:seal" => answer script.sealAnswer; pure script.sealRun
  | "runner:theorem-build" => pure script.theorems
  | "runner:build" => pure script.build
  | "runner:rows" | "runner:witness-rows" =>
    let manifest ← IO.FS.readFile (cwd / ((envOf env "CONCRETE_TEST_MANIFEST").getD "tests/manifest.tsv"))
    let ids := ((lines manifest).drop 1).filterMap fun l => match l.splitOn "\t" with
      | id :: _ :: _ => if id.isEmpty then none else some id
      | _ => none
    let registered := site == "runner:rows"
    let accepted := if registered then ids else ids.takeWhile (!script.witnessRefused.contains ·)
    let refused := (ids.drop accepted.length).head?
    let rows := if script.fullImports != 0 then ""
      else String.join (accepted.map (rowRecords ·)) ++
        (match refused with | some id => s!"{id}\texpect\truns\n{id}\temit\t19\n" | none => "") ++
        (if registered then rowRecords "fake_row" script.rowRuns else "")
    let extra := if registered then String.join (script.rowsExtra.map fun r => s!"{r.name}\t{r.step}\t{r.value}\n") else ""
    let (rows, fail, exit) := match script.rowsStop, registered with
      | some cls, true =>
        (rows ++ extra ++ s!"tests/slice0/lcb_value_limit.con [llvm]\tcli\t{cls}\n", script.rowsFail, (script.rowsExit.getD 1))
      | _, true => (rows ++ extra, script.rowsFail, script.rowsExit.getD (if script.fullImports == 0 then 0 else 1))
      | _, false => (rows, 0, if script.fullImports == 0 && refused.isNone then 0 else 1)
    let some records := envOf env "CONCRETE_TEST_OUTCOMES" | throw (IO.userError "fake: no records file")
    IO.FS.writeFile records (s!"library\tbuild\t0\ntests:emitter-full-imports\tbuild\t{script.fullImports}\n" ++ rows ++ s!"gate\tfail\t{fail}\ngate\texit\t{exit}\n")
    pure ⟨.exited exit.toUInt32, if registered then script.rowsOut else ""⟩
  | "runner:cli-witness" =>
    if script.cliWitness.code != some 0 then return script.cliWitness
    let some out := envOf env "WC_OUT" | throw (IO.userError "fake: no output directory")
    IO.FS.createDirAll (cwd / out)
    for b in ["lcb", "llvm"] do IO.FS.writeFile (cwd / out / s!"{b}.exe") ""
    pure ⟨.exited 0, ""⟩
  | "runner:witness-run" =>
    let some stderr := envOf env "WC_STDERR" | throw (IO.userError "fake: no stderr file")
    IO.FS.writeFile stderr ""
    answer script.witnessAnswer
    pure ⟨.exited 0, ""⟩
  | "runner:enumeration-case" =>
    let some log := envOf env "WC_LOG" | throw (IO.userError "fake: no log directory")
    let first := ((← calls.get).filter (· == site)).length == 1
    let (exit, name, text) := if first then script.caseBefore else script.caseAfter
    IO.FS.createDirAll log
    IO.FS.writeFile ((log : FilePath) / name) text
    pure ⟨.exited exit, ""⟩
  -- The harness's validation is not run here: `traceControl` runs it on these controls' observations.
  | "runner:enumeration-trace" => answer (some "0\n"); pure ⟨.exited 0, ""⟩
  | "runner:ranges" =>
    -- Lean's ranges of each file named after the helper: a command per non-empty line, and a
    -- theorem declaration over each line `theorem NAME …`.
    let files := (text.splitOn " ").filterMap fun t =>
      if t.endsWith ".lean'" && !(t.splitOn "declaration_ranges").length > 1 then some ((t.drop 1).dropEnd 1).toString else none
    let mut out := ""
    for file in files do
      for (l, i) in (lines (← IO.FS.readFile (cwd / file))).zipIdx do
        if l.isEmpty then continue
        let range := s!"{i + 1}\t0\t{i + 2}\t0"
        out := out ++ s!"command\t{file}\t{range}\n"
        if let "theorem" :: name :: _ := l.splitOn " " then
          out := out ++ s!"declaration\t{file}\ttheorem\t{name}\t{range}\n"
    pure ⟨.exited 0, out⟩
  | "runner:emitter-run" =>
    if script.emitterAnswers then answer (some s!"{(script.emitterRun.code).getD 0}\n")
    pure script.emitterRun
  | _ => pure ⟨.exited 0, ""⟩

def pristine : Mutant := (mutants.find? (·.id == "pristine")).getD c2

/-- The probe: the pristine control's witnesses, no patches; `control` its requirement, if any. -/
def probe (control : Option Control := none) : Mutant :=
  { pristine with id := if control.isSome then "probe-control" else "probe", control }

/-- A probe that is not the pristine control, so its verdict names what stops it: `witnesses`. -/
def subject (witnesses : List Witness := []) : Mutant :=
  { pristine with id := "subject", witnesses, control := none }

/-- `measure` (and `controlled`) on the mutant `m`, with the fake processes ending as `script`, a
failure injected at `fault` and `Concrete/Probe.lean` holding `probeFile` (where `sourceError`
lies: by default an `example`, a fixture): the verdict and the sites called, in order. -/
def dispatch (m : Mutant) (script : Script) (fault : Option (String × FaultKind))
    (probeFile : String := "example : probe = 1 := rfl\n") : IO (Verdict × List String) := do
  let dir ← IO.FS.createTempDir
  try
    let slot := dir / "slot"
    IO.FS.createDirAll (slot / "tests")
    IO.FS.createDirAll (slot / "Concrete")
    IO.FS.writeFile (slot / "tests/manifest.tsv") "id\tprogram\texpect\tslice\n"
    IO.FS.writeFile (slot / "Concrete/Probe.lean") probeFile
    let calls ← IO.mkRef []
    let v ← runMutant { run := fake script calls, fault, lakeFault := (lakeFaultMark ++ ·) } dir slot (dir / "out") m
    return (v, ← calls.get)
  finally
    IO.FS.removeDirAll dir

/-- The fault controls: for each runner site, the probe's verdict is final without a fault and
`INCOMPLETE` with the site's registered failure injected there (`ToolSite.fault`, classed by the
site's own classifier); the emitter's sites are reached when the fixtures fail (`emitterRows`),
the others on a passing run. -/
def faultControls : IO Unit := do
  let fixturesFail : Script := { build := sourceError, fullImports := 1 }
  for site in toolSites.filter (fun t => t.file == runnerFile && !t.site.startsWith "runner:enumeration") do
    let script := if site.site.startsWith "runner:emitter" || site.site == "runner:ranges" then fixturesFail else {}
    let (baseline, calls) ← dispatch (probe) script none
    unless final baseline.verdict && calls.contains site.site do
      throw (IO.userError s!"fault control {site.site}: the baseline is `{baseline.verdict}`, calls {calls}")
    let (v, _) ← dispatch (probe) script (some (site.site, site.fault))
    unless v.verdict.startsWith "INCOMPLETE: " do
      throw (IO.userError s!"fault control {site.site} ({site.fault.name}): an injected failure gives `{v.verdict}`")

#eval faultControls

/-- The SHA-256 of `text` in lowercase hexadecimal, computed by `sha256sum`: the controls below derive
each digest from the bytes it stands for, never from `plants`. -/
def sha256 (text : String) : IO String := do
  let o ← IO.Process.output { cmd := "sha256sum" } (some text)
  let digest := (o.stdout.take 64).toString
  unless o.exitCode == 0 && lowerHex 64 digest do throw (IO.userError s!"sha256sum failed: {o.stderr}")
  return digest

/-- The two runs of one plant's case, written from what its images and the specification do. -/
structure StatedRuns where
  id : String
  before : CaseLine
  after : CaseLine

/-- The plants' runs, independently of `plants`: each image by how its process ended and the diagnostic
it printed on stderr (none printed anything on stdout), and the specification's answer. -/
def statedRuns : IO (List StatedRuns) := do
  let none_ ← sha256 ""
  let image (ending stderr : String) : IO String := return s!"{ending}:{none_}:{← sha256 stderr}"
  let build := s!"build=exited:0:0:{none_}:{none_} err= out"
  let passing (answer image : String) : CaseLine :=
    { exit := 0, verdict := "pass", answer, build, llvm := image, lcb := image, program := none }
  let mismatch (before : CaseLine) (program : String) : CaseLine :=
    { before with exit := 1, verdict := "MISMATCH", program := some program.quote }
  let v6 := passing "trap 134 \"concrete: trap: overflow at main.con:2:22 (site 2)\\n\""
    (← image "exited:134" "concrete: trap: overflow at main.con:2:22 (site 2)\n")
  let n7 := passing "exit 255" (← image "exited:255" "")
  let x1 := passing "exit 128" (← image "exited:128" "")
  return [
    ⟨"V6-llvm-trap-word-saturates", v6,
      { mismatch v6 "fn main ( ) -> u8 {\n    return 0 + 0 + 1 + 255 ;\n}\n" with
        llvm := ← image "exited:134" "concrete: trap: overflow at main.con:2:18 (site 1)\n" }⟩,
    ⟨"N7-runtime-exit-threshold-255", n7,
      { mismatch n7 "fn main ( ) -> u8 {\n    return 255 ;\n}\n" with
        lcb := ← image "signaled:6" "concrete: runtime: invalid result word\n" }⟩,
    ⟨"X1-evaluator-traps-at-128", x1,
      { mismatch x1 "fn main ( ) -> u8 {\n    return 127 + 1 ;\n}\n" with
        answer := "trap 134 \"concrete: trap: overflow at main.con:2:16 (site 0)\\n\"" }⟩]

/-- The trace the harness records for the image observation `image` (`CaseLine.llvm`), with the raw wait
status `wait`, by default the one that gives its ending (a signal without a core dump). -/
def imageTrace (image : String) (wait : Option String := none) : String :=
  match image.splitOn ":" with
  | [cls, value, out, err] =>
    let own := match cls, value.toNat? with
      | "exited", some n => toString (n * 256)
      | "signaled", some n => toString n
      | _, _ => "-"
    s!"{cls}:{value}:{wait.getD own}:{out}:{err}"
  | _ => image

/-- The observation field of the line `l`: `-` on an `INFRA` line, as the harness writes it. -/
def caseTrace (l : CaseLine) : String :=
  if l.verdict == "INFRA" then "-" else s!"{l.build} lcb={imageTrace l.lcb} llvm={imageTrace l.llvm}"

/-- The harness's run `l` of the plant `p`'s case, recording the observation `trace`: the exit status,
the log's file name and the log, whose line has the detail (here `-`) and the program when it does not
pass. -/
def caseRun (p : Plant) (l : CaseLine) (trace : String) : UInt32 × String × String :=
  (l.exit.toUInt32, s!"shard-{p.case}-of-{p.cases}.tsv",
    s!"# header\n{p.case}\tE\t{p.route}\t{l.verdict}\tkey\t{l.answer}\t{trace}" ++
      (match l.program with | some q => s!"\t-\t{q}\n" | none => "\n"))

/-- One control of a plant: the harness's two runs, the failure injected, if any, and how the verdict of
`runPlant` must start. -/
structure PlantControl where
  plant : Plant
  label : String
  wanted : String
  before : CaseLine
  after : CaseLine
  fault : Option (String × FaultKind) := none

/-- The verdict of `runPlant` on the plant `p`, without its patches, when the harness's two runs are
`before` and `after`, recording the observations `traces`, and `fault` is injected. `validate`, if given,
runs the trace validation instead of the fake. -/
def plantRun (p : Plant) (before after : CaseLine) (fault : Option (String × FaultKind) := none)
    (traces : String × String := (caseTrace before, caseTrace after)) (validate : Option Exec := none) :
    IO String := do
  let dir ← IO.FS.createTempDir
  try
    IO.FS.createDirAll (dir / "slot")
    let script : Script := { caseBefore := caseRun p before traces.1, caseAfter := caseRun p after traces.2 }
    let calls ← IO.mkRef []
    let run := fun site cwd secs grace text env => match validate with
      | some v => if site == "runner:enumeration-trace" then v.run site cwd secs grace text env
          else fake script calls site cwd secs grace text env
      | none => fake script calls site cwd secs grace text env
    let x : Exec := { run, fault, lakeFault := (lakeFaultMark ++ ·) }
    runPlant x dir (dir / "slot") (dir / "out") { p with mutant := { p.mutant with patches := [] } }
  finally IO.FS.removeDirAll dir

/-- The controls of every plant of `plants`, from its stated runs (`statedRuns`): caught on exactly those;
`INCOMPLETE` with a failure injected at each of its sites, or with a case that did not finish; and not
caught when one thing else changed, above all when the planted image is missing. Every observation is one
the harness may record (`traceControl`). -/
def plantCases : IO (List PlantControl) := do
  let stated ← statedRuns
  unless stated.map (·.id) == plants.map (·.mutant.id) do
    throw (IO.userError "plant controls: the stated runs are not those of the plants, in order")
  let none_ ← sha256 ""
  let other ← sha256 "other"
  let missing := s!"missing:-:{none_}:{none_}"
  let mut all := []
  for (p, runs) in plants.zip stated do
    let (pass, fail) := (runs.before, runs.after)
    -- The planted part changed to something other than the stated wrong result.
    let planted (value : String) : CaseLine := match p.side with
      | .llvm => { fail with llvm := value }
      | .lcb => { fail with lcb := value }
      | .specification => { fail with answer := value }
    let others := match p.side with
      | .specification => ["exit 127", "exit 134", overflowAt 16 1, overflowAt 12 0]
      | side =>
        let wrong := if side == PlantSide.llvm then fail.llvm else fail.lcb
        let ending := ":".intercalate ((wrong.splitOn ":").take 2)
        let stderr := ((wrong.splitOn ":").getLast?).getD ""
        [missing, s!"timeout:-:{none_}:{none_}", s!"exited:1:{none_}:{none_}", s!"exited:42:{none_}:{none_}",
          s!"signaled:11:{none_}:{none_}", s!"{ending}:{other}:{stderr}", s!"{ending}:{none_}:{other}"]
    all := all ++ [⟨p, "the stated runs", "CAUGHT", pass, fail, none⟩] ++
      (toolSites.filter fun t => t.site == "runner:reset" || t.site.startsWith "runner:enumeration").map
        (fun t => ⟨p, s!"a failure at {t.site}", "INCOMPLETE: ", pass, fail, some (t.site, t.fault)⟩) ++
      [⟨p, "the harness exits 3", "INCOMPLETE: ", pass, { fail with exit := 3 }, none⟩,
        ⟨p, "a timeout", "INCOMPLETE: ", pass, { fail with verdict := "TIMEOUT" }, none⟩,
        ⟨p, "an INFRA line", "INCOMPLETE: ", { pass with exit := 1, verdict := "INFRA", program := fail.program }, fail, none⟩] ++
      others.map (fun value => ⟨p, s!"the planted part is {value}", "NOT CAUGHT", pass, planted value, none⟩) ++
      [("nothing changed", pass, pass),
        ("a failure before the patch", fail, fail),
        ("another answer before the patch", { pass with answer := "exit 1" }, fail),
        ("another image before the patch", { pass with lcb := missing }, fail),
        ("exit 1 on the passing line", { pass with exit := 1 }, fail),
        ("exit 0 on the mismatch", pass, { fail with exit := 0 }),
        ("the verdict `pass` after the patch", pass, { fail with verdict := "pass" }),
        ("the verdict `GAP` after the patch", pass, { fail with verdict := "GAP" }),
        ("another program", pass, { fail with program := some "q".quote }),
        ("another build observation", pass, { fail with build := s!"build=exited:0:0:{other}:{none_} err= out" }),
        ("both images missing", pass, { fail with llvm := missing, lcb := missing })].map
        (fun (label, before, after) => ⟨p, label, "NOT CAUGHT", before, after, none⟩) ++
      -- A second part changed beside the planted one.
      (if p.side == .llvm then [] else [⟨p, "the LLVM image changed too", "NOT CAUGHT", pass, { fail with llvm := missing }, none⟩]) ++
      (if p.side == .lcb then [] else [⟨p, "the LCB image changed too", "NOT CAUGHT", pass, { fail with lcb := missing }, none⟩]) ++
      (if p.side == .specification then [] else [⟨p, "the answer changed too", "NOT CAUGHT", pass, { fail with answer := "exit 1" }, none⟩])
  return all

/-- Every control of `plantCases` through the fake processes, and the reading of the log itself: another
case, and no case line. -/
def plantControls : IO Unit := do
  for c in ← plantCases do
    let v ← plantRun c.plant c.before c.after c.fault
    unless v.startsWith c.wanted do
      throw (IO.userError s!"plant control {c.plant.mutant.id}, {c.label}: `{v}`, not {c.wanted}")
  for (p, runs) in plants.zip (← statedRuns) do
    let trace := caseTrace runs.before
    let (_, _, text) := caseRun p runs.before trace
    unless (p.read 0 text).toOption == some (trace, runs.before) &&
        ({ p with case := p.case + 1 }.read 0 text).toOption.isNone && (p.read 0 "# header\n").toOption.isNone do
      throw (IO.userError s!"plant control {p.mutant.id}: a log is misread")

#eval plantControls

/-- The emitter's answer, through the dispatch (the fixtures fail, so the narrow emitter runs the
witness rows): its exit 1 is an observation that differs only when the emitter reported it
(`Concrete.CheckAnswer`); the same exit 1 from Lake against a missing workspace, from Lean
missing the compiled emitter's module, or from an exception that escaped the emitter (which
`Concrete.CheckAnswer` never reports), reports nothing and is `INCOMPLETE`. -/
def answerControls : IO Unit := do
  let fixturesFail : Script := { build := sourceError, fullImports := 1 }
  let (v, _) ← dispatch (probe) { fixturesFail with emitterRun := ⟨.exited 1, "differs"⟩ } none
  unless final v.verdict && (v.witness.splitOn "(exit 1)").length > 1 do
    throw (IO.userError s!"answer control: a reported exit 1 gives `{v.verdict}`: {v.witness}")
  for (what, run) in [("Lake against a missing workspace", lakeMissingWorkspace), ("a missing module", missingModule),
      ("a helper exception", helperException)] do
    let (v, _) ← dispatch (probe) { fixturesFail with emitterRun := run, emitterAnswers := false } none
    unless v.verdict.startsWith "INCOMPLETE: the narrow emitter on " do
      throw (IO.userError s!"answer control: {what} gives `{v.verdict}`")

#eval answerControls

/-- The launch controls, through the dispatch: a witness program's status is its observation only
when the watchdog that started it reports that it ran (`programClass`). A program that ran and
exited 127 is an observation (it differs from the pristine one); the watchdog's `launch-failed`
(the executable missing, or a limit it could not set under a lower hard limit), no report at all,
or a report the watchdog never writes, are `INCOMPLETE`. In the rows, a run `tests.sh` recorded
`incomplete` (as it records `launch-failed`) is `INCOMPLETE`, never a row that differs. -/
def launchControls : IO Unit := do
  let (v, _) ← dispatch (subject [lit255]) { witnessAnswer := some "exit 127\n" } none
  unless v.verdict.startsWith "SURVIVOR: miscompiles" && (v.witness.splitOn "exit 127").length > 1 do
    throw (IO.userError s!"launch control: a program that exits 127 gives `{v.verdict}`")
  for answer in [some "launch-failed\n", none, some "exit 127", some "127\n", some "exit 256\n"] do
    let (v, _) ← dispatch (subject [lit255]) { witnessAnswer := answer } none
    unless v.verdict.startsWith "INCOMPLETE: lit255: the lcb executable: a tool failure" do
      throw (IO.userError s!"launch control: the watchdog's report {answer} gives `{v.verdict}`")
  let (v, _) ← dispatch (subject) { rowRuns := ("incomplete", "ok"), rowsFail := 1, rowsExit := some 1 } none
  unless v.verdict.startsWith "INCOMPLETE: tests.sh rows row fake_row: a run did not finish" do
    throw (IO.userError s!"launch control: a row run recorded incomplete gives `{v.verdict}`")

#eval launchControls

/-- The replay-difference control (C2) through the dispatch, on C2's own witnesses and
requirement: the registered rows stop at the replay comparison's refusal of a row's public CLI
build, and the CLI witness `chain` is refused with its line. C2's requirement holds (its verdict
is the measured one); the same run under the requirement that the rows pass, or rows stopped by
another refusal class, is `CONTROL FAILED`; a run whose `chain` is refused by another code while
the registered row's refusal carries the replay line is `INCOMPLETE`: C2's evidence is `chain`'s
own observation of the replay comparison's refusal, never another witness's or a registered
row's text, and a run without it shows nothing about the control. -/
def replayControl : IO Unit := do
  let line := "TOOL-FAILURE: incomplete (llvm native build differs from its pinned replay)"
  let replay : Script := { rowsStop := some "replay-differs", cliWitness := ⟨.exited 2, line⟩ }
  let some required := c2.control | throw (IO.userError "replay control: C2 has no requirement")
  -- C2's own witnesses and requirement, without its patch (the fake processes plant its effect).
  let control (c : Control) : Mutant := { c2 with patches := [], control := some c }
  let (v, _) ← dispatch (control required) replay none
  unless v.verdict.startsWith "REFUSES A VALID PROGRAM" && required.rows.met v.rows do
    throw (IO.userError s!"replay control: C2's run gives `{v.verdict}`, rows `{v.rows}`")
  let (v, _) ← dispatch (control { required with rows := .pass }) replay none
  unless v.verdict.startsWith "CONTROL FAILED: REFUSES A VALID PROGRAM" do
    throw (IO.userError s!"replay control: under passing rows C2's run gives `{v.verdict}`")
  let (v, _) ← dispatch (control required) { replay with rowsStop := some "refusal BACKEND-LIMIT" } none
  unless v.verdict.startsWith "CONTROL FAILED: REFUSES A VALID PROGRAM" do
    throw (IO.userError s!"replay control: rows stopped by a limit give `{v.verdict}`")
  -- Borrowed evidence: the row's refusal carries the replay line, `chain` another refusal.
  let borrowed := { replay with
    cliWitness := ⟨.exited 1, "CORE-CHECK: checker refusal: unreachable code"⟩, rowsOut := line }
  let (v, _) ← dispatch (control required) borrowed none
  unless v.verdict.startsWith "INCOMPLETE: the control's evidence is not its witness's own observation" &&
      (v.witness.splitOn line).length > 1 do
    throw (IO.userError s!"replay control: chain refused by CORE-CHECK gives `{v.verdict}`")

#eval replayControl

/-- The build controls: a Lake failure without a source error, in the theorem build or in the
default build, is `INCOMPLETE`; the same build failing at a source position is a kill by the build
only when a theorem's own range holds it (`theoremKill`) and names the fixtures only when a
declaration's or a command's range holds it (`fixtureKill`); an error in an `example`, in a
`#check` below a theorem, at a position no range holds, or with the ranges unavailable
(`runner:ranges` failed), is `INCOMPLETE`. The fake `runner:ranges` gives each non-empty line its
command range, and each `theorem NAME` line its theorem range (`fake`). The probe file `Concrete/Probe.lean` holds the
declaration each control needs. -/
def buildControls : IO Unit := do
  let expect (what probe : String) (script : Script) (ok : Verdict → Bool)
      (fault : Option (String × FaultKind) := none) : IO Unit := do
    let (v, _) ← dispatch (subject) script fault probe
    unless ok v && signatureForm v.verdict v.signature do throw (IO.userError s!"build control {what}: `{v.verdict}` signature `{v.signature}`")
  let inTheorem := "theorem probe_holds : probe = 1 := rfl\n"
  let inExample := "example : probe = 1 := rfl\n"
  expect "theorem build, tool failure" inTheorem { theorems := lakeFailure } (·.verdict.startsWith "INCOMPLETE: theorem build: a tool failure")
  expect "theorem build, error in a theorem" inTheorem { theorems := sourceError } fun v =>
    v.verdict == "killed: build" && v.signature == "build: theorem probe_holds"
  -- An error in a command below a theorem (line 2) lies in the command's range, not the theorem's.
  expect "theorem build, error in a command after a theorem" (inTheorem ++ "#check missingName\n")
      { theorems := ⟨.exited 1, "error: ./Concrete/Probe.lean:2:7: unknown identifier 'missingName'\nerror: build failed"⟩ }
    (·.verdict.startsWith "INCOMPLETE: no Lean error of the theorem build lies in a theorem's own range (#check missingName)")
  expect "theorem build, ranges unavailable" inTheorem { theorems := sourceError } (fault := some ("runner:ranges", .lake))
    (·.verdict.startsWith "INCOMPLETE: the declaration ranges: a tool failure")
  expect "theorem build, error in an example" inExample { theorems := sourceError }
    (·.verdict.startsWith "INCOMPLETE: no Lean error of the theorem build lies in a theorem's own range")
  expect "theorem build, error in no declaration" "" { theorems := sourceError }
    (·.verdict.startsWith "INCOMPLETE: no Lean error of the theorem build lies in a theorem's own range")
  expect "seal and theorem build" inTheorem { sealAnswer := some "1\n", sealRun := ⟨.exited 1, ""⟩, theorems := sourceError } fun v =>
    v.verdict == "killed: seal + build" && v.signature == "seal: answer 1; build: theorem probe_holds"
  expect "seal exits 1 without its answer" inTheorem { sealAnswer := none, sealRun := ⟨.exited 1, ""⟩, theorems := sourceError }
    (·.verdict.startsWith "INCOMPLETE: seal: a tool failure")
  expect "default build, tool failure" inTheorem { build := lakeFailure } (·.verdict.startsWith "INCOMPLETE: lake build: a tool failure")
  expect "default build, error in an example" inExample { build := sourceError, fullImports := 1 } fun v =>
    v.verdict == "killed: fixtures (no witness change)" && v.signature == "fixtures: example : probe = 1 := rfl"
  expect "default build, error in no declaration" "" { build := sourceError, fullImports := 1 }
    (·.verdict.startsWith "INCOMPLETE: no Lean error of the default build lies in a declaration's or command's range")

#eval buildControls

/-- The kills of the catalogue's forms, through the dispatch: each is `killed` with its
signature, the positive evidence of the checks it names, and the same failure without that
evidence is `INCOMPLETE`. Rows that differ (V1, V2: a run's `differs` record), a check that
recorded its failure (P2: the nested dual-route harness, `check_failed`), seal, fixtures and rows
together (N2, N5, N7). A rows failure without a record of a row or a check (a command that failed
outside every check), a `fail` flag without such a record, a check record without the flag, and a
passing exit with a recorded failure are `INCOMPLETE`. -/
def killControls : IO Unit := do
  let expect (what : String) (m : Mutant) (script : Script) (ok : Verdict → Bool) : IO Unit := do
    let (v, _) ← dispatch m script none
    unless ok v && signatureForm v.verdict v.signature do throw (IO.userError s!"kill control {what}: `{v.verdict}` signature `{v.signature}`")
  let differs : Script := { rowRuns := ("differs", "ok"), rowsFail := 1, rowsExit := some 1 }
  expect "rows differ" (subject [lit255]) { differs with witnessAnswer := some "exit 134\n" } fun v =>
    v.verdict == "killed: rows (witness: miscompiles)" && v.signature == "rows: differs fake_row"
  let check : Script := { rowsExtra := [⟨"dual-route harness", "check", "failed"⟩], rowsFail := 1, rowsExit := some 1 }
  expect "a check failed" (subject) check fun v =>
    v.verdict == "killed: rows (no witness change)" && v.signature == "rows: check dual-route harness"
  -- A label holding the items' separator: the row the runner writes is one it reads back.
  let comma : Script := { check with rowsExtra := [⟨"harness: got 133, expected 134", "check", "failed"⟩] }
  expect "a check whose label has a comma" (subject) comma fun v =>
    v.signature == "rows: check harness: got 133; expected 134"
  expect "seal and rows" (subject) { differs with sealAnswer := some "1\n", sealRun := ⟨.exited 1, ""⟩ } fun v =>
    v.verdict == "killed: seal + rows (no witness change)" && v.signature == "seal: answer 1; rows: differs fake_row"
  expect "rows fail with no record" (subject) { rowsExit := some 1 }
    (·.verdict.startsWith "INCOMPLETE: tests.sh rows exited 1 with no failure")
  expect "a fail flag with no record" (subject) { rowsFail := 1, rowsExit := some 1 }
    (·.verdict.startsWith "INCOMPLETE: tests.sh rows a fail flag 1")
  expect "a check record without the flag" (subject) { check with rowsFail := 0 }
    (·.verdict.startsWith "INCOMPLETE: tests.sh rows a fail flag 0")
  expect "exit 0 with a failure" (subject) { check with rowsExit := some 0 }
    (·.verdict.startsWith "INCOMPLETE: tests.sh rows exited 0 with a recorded failure")
  expect "a check record not `failed`" (subject) { check with rowsExtra := [⟨"x", "check", "passed"⟩] }
    (·.verdict.startsWith "INCOMPLETE: tests.sh rows a check record")
  expect "an unknown step" (subject) { rowsExtra := [⟨"x", "verdict", "1"⟩] }
    (·.verdict.startsWith "INCOMPLETE: tests.sh rows an unknown record step")

#eval killControls

/-- The witness passes, through the dispatch: a refused witness row stops its pass, and the rows after
it are observed in a further one, so the verdict names every refused row and a row that fits its
expectation is not among them. R2's witnesses, in their order. -/
def witnessPassControls : IO Unit := do
  let expect (refused : List String) (passes : Nat) (observed : List String) : IO Unit := do
    let (v, calls) ← dispatch (subject [selfAdd, residualTrap]) { witnessRefused := refused } none
    let ran := (calls.filter (· == "runner:witness-rows")).length
    unless final v.verdict && ran == passes && v.observed.map (·.witness) == observed &&
        v.verdict.startsWith "REFUSES A VALID PROGRAM" == !observed.isEmpty do
      throw (IO.userError s!"witness passes, {refused} refused: `{v.verdict}` after {ran} passes: {v.witness}")
  expect [] 1 []
  expect ["wc_self_add"] 2 ["self_add"]
  expect ["wc_residual_trap"] 1 ["residual_trap"]
  expect ["wc_self_add", "wc_residual_trap"] 2 ["self_add", "residual_trap"]

#eval witnessPassControls

/-- The build guard, through the dispatch: a control whose default build fails is `CONTROL
FAILED` and no later step runs (the CLI build, the rows, the witnesses). The same control with
the build passing runs every step. -/
def buildGuardControl : IO Unit := do
  let control := probe (some { verdict := "SURVIVOR", evidence := some ("lit255", .observed "exit") })
  let (v, calls) ← dispatch control { build := sourceError } none
  let later := ["runner:cli-build", "runner:rows", "runner:witness-rows", "runner:cli-witness",
    "runner:witness-run", "runner:emitter", "runner:emitter-run"]
  unless v.verdict == "CONTROL FAILED: the default build fails" && !calls.any later.contains do
    throw (IO.userError s!"build guard: `{v.verdict}` after calls {calls}")
  let (_, calls) ← dispatch control {} none
  unless ["runner:cli-build", "runner:rows", "runner:witness-rows", "runner:cli-witness"].all calls.contains do
    throw (IO.userError s!"build guard: a passing control called only {calls}")

#eval buildGuardControl

def recordsWith (cli : String) : List Record :=
  [⟨"library", "build", "0"⟩, ⟨"r", "expect", "runs"⟩, ⟨"r", "emit", "0"⟩, ⟨"r", "build", "0"⟩, ⟨"r", "llvm", "ok"⟩, ⟨"r", "lcb", "ok"⟩,
    ⟨"tests/slice0/lcb_value_limit.con [llvm]", "cli", cli⟩, ⟨"gate", "fail", "0"⟩, ⟨"gate", "exit", "1"⟩]

def rowsOutcome (cli : String) : String :=
  match readRows 1 (recordsWith cli) with
  | .ok run => s!"ok {run.stoppedByRefusal.isSome}"
  | .error _ => "INCOMPLETE"

-- A failed link (`TOOL-FAILURE`, exit 2) is INCOMPLETE; the replay comparison's refusal and a
-- limit stop the run at the compiler's refusal; an unknown class is INCOMPLETE too.
-- Each step of each name is recorded once: a second gate exit, even an equal one, is refused.
#guard (readRows 1 (recordsWith "replay-differs" ++ [⟨"gate", "exit", "0"⟩])).toOption.isNone
#guard (readRows 1 (recordsWith "replay-differs" ++ [⟨"gate", "exit", "1"⟩])).toOption.isNone
#guard rowsOutcome "tool-failure" == "INCOMPLETE"
#guard rowsOutcome "timeout" == "INCOMPLETE"
#guard rowsOutcome "replay-differs" == "ok true"
#guard rowsOutcome "refusal BACKEND-LIMIT" == "ok true"
#guard rowsOutcome "refusal TOOL-FAILURE" == "INCOMPLETE"
#guard rowsOutcome "2" == "INCOMPLETE"
-- A passing run needs a row and no failure: exit 0 with the fail flag, or with no row, is refused.
def passing : List Record :=
  [⟨"library", "build", "0"⟩, ⟨"r", "expect", "runs"⟩, ⟨"r", "emit", "0"⟩, ⟨"r", "build", "0"⟩, ⟨"r", "llvm", "ok"⟩, ⟨"r", "lcb", "ok"⟩,
    ⟨"gate", "fail", "0"⟩, ⟨"gate", "exit", "0"⟩]
#guard (readRows 0 passing).toOption.isSome
#guard (readRows 0 (passing.map fun r => if r.name == "gate" && r.step == "fail" then { r with value := "1" } else r)).toOption.isNone
#guard (readRows 0 (passing.filter (·.name != "r"))).toOption.isNone
-- A row's emit that differs stops the gate (exit 1) without the fail flag; a reported refusal (19)
-- is the compiler's refusal; an unusable input (2) is INCOMPLETE.
def emitted (code : String) : List Record :=
  [⟨"library", "build", "0"⟩, ⟨"r", "expect", "runs"⟩, ⟨"r", "emit", code⟩, ⟨"gate", "fail", "0"⟩, ⟨"gate", "exit", "1"⟩]
#guard ((readRows 1 (emitted "10")).toOption.map (·.differing)) == some ["r"]
#guard ((readRows 1 (emitted "19")).toOption.bind (·.stoppedByRefusal)) == some ("r", "emit 19")
#guard (readRows 1 (emitted "2")).toOption.isNone
-- A build of the gate's own that fails (here the full-import emitter's imports, the library root
-- `Concrete`) stops it before any row, without the fail flag: no row ran. With the flag (as
-- `compiled_emitter` set it before it recorded its builds), or with a row after it, the run says
-- nothing. A row's own native build is the row's, not the gate's.
def importsFailed : List Record :=
  [⟨"library", "build", "0"⟩, ⟨"tests:emitter-full-imports", "build", "1"⟩, ⟨"gate", "fail", "0"⟩, ⟨"gate", "exit", "1"⟩]
#guard ((readRows 1 importsFailed).toOption.map (·.runnable)) == some false
#guard (readRows 1 (importsFailed.map fun r => if r.step == "fail" then { r with value := "1" } else r)).toOption.isNone
#guard (readRows 1 (importsFailed.take 2 ++ [⟨"r", "expect", "emit-only"⟩, ⟨"r", "emit", "0"⟩] ++ importsFailed.drop 2)).toOption.isNone
#guard (readRows 0 (passing.map fun r => if r.name == "library" then { r with value := "1" } else r)).toOption.isNone
#guard gateBuilds passing == [("library", "0")]
#guard failedGateBuilds importsFailed == ["tests:emitter-full-imports"]
-- A gate build's status is an exit status: any other value (here `bogus` in place of the failed
-- emitter build, which without the check reads as a run stopped by that build) is refused.
#guard (readRows 1 (importsFailed.map fun r => if r.name == "tests:emitter-full-imports" then { r with value := "bogus" } else r)).toOption.isNone
-- The boundary: 255 is an exit status, so the failed build stops the run; 256 is none, and is refused.
#guard ((readRows 1 (importsFailed.map fun r => if r.name == "tests:emitter-full-imports" then { r with value := "255" } else r)).toOption.map (·.runnable)) == some false
#guard (readRows 1 (importsFailed.map fun r => if r.name == "tests:emitter-full-imports" then { r with value := "256" } else r)).toOption.isNone
-- A row is read by its recorded form: a row that runs needs its build and both runs, so its emit
-- alone is no pass; an emit-only row has no run record; a row without a form, or with one value
-- outside ok/differs/incomplete beside the other's `differs`, says nothing.
def passingWith (row : List Record) : List Record :=
  [⟨"library", "build", "0"⟩] ++ row ++ [⟨"gate", "fail", "0"⟩, ⟨"gate", "exit", "0"⟩]
#guard (readRows 0 (passingWith [⟨"r", "expect", "runs"⟩, ⟨"r", "emit", "0"⟩])).toOption.isNone
#guard (readRows 0 (passingWith [⟨"r", "expect", "emit-only"⟩, ⟨"r", "emit", "0"⟩])).toOption.isSome
#guard (readRows 0 (passingWith [⟨"r", "expect", "emit-only"⟩, ⟨"r", "emit", "0"⟩, ⟨"r", "build", "0"⟩])).toOption.isNone
#guard (readRows 0 (passingWith [⟨"r", "emit", "0"⟩])).toOption.isNone
#guard (readRows 0 (passingWith [⟨"r", "expect", "exit"⟩, ⟨"r", "emit", "0"⟩])).toOption.isNone
#guard (readRows 1 ((passing.filter (·.name != "gate")).map (fun r =>
    if r.step == "llvm" then { r with value := "bogus" } else if r.step == "lcb" then { r with value := "differs" } else r) ++
  [⟨"gate", "fail", "1"⟩, ⟨"gate", "exit", "1"⟩])).toOption.isNone
#guard rowClass [⟨"r", "expect", "runs"⟩, ⟨"r", "emit", "0"⟩, ⟨"r", "build", "0"⟩, ⟨"r", "llvm", "ok"⟩, ⟨"r", "lcb", "differs"⟩] "r" matches .differs

-- The CLI witnesses: only the replay comparison's `TOOL-FAILURE` is a refusal.
#guard replayRefusal "TOOL-FAILURE: incomplete (llvm native build differs from its pinned replay)"
#guard !replayRefusal "TOOL-FAILURE: incomplete (llvm native build rejected: the link failed)"

-- The classifiers: a CLI that is missing (127) or fails a link is a tool failure, never a crash
-- or a refusal of the compiler; its coded refusal and the replay comparison's line are answers;
-- the version report is not a diagnostic.
#guard cliClass ⟨.exited 127, "bash: .lake/build/bin/concrete: No such file or directory"⟩ == .toolFailure
#guard cliClass ⟨.exited 2, "TOOL-FAILURE: incomplete (llvm native build rejected: the link failed)"⟩ == .toolFailure
#guard cliClass ⟨.exited 2, "TOOL-FAILURE: incomplete (llvm native build differs from its pinned replay)"⟩ == .answer 2
#guard cliClass ⟨.exited 1, "language-rules version 0.1\nCORE-CHECK: refused"⟩ == .answer 1
#guard cliClass ⟨.exited 1, "uncaught exception: boom"⟩ == .toolFailure
#guard cliClass ⟨.timedOut, ""⟩ == .timeout
-- Lake: a failure is the sources' only with a Lean error at a source position.
#guard lakeClass ⟨.exited 1, "error: build failed"⟩ == .toolFailure
#guard lakeClass ⟨.exited 1, "error: Concrete/A.lean:3:4: unknown identifier 'x'"⟩ == .answer 1
#guard lakeClass ⟨.exited 1, "Concrete/A.lean:3:4: error: unknown identifier 'x'"⟩ == .answer 1
#guard lakeClass ⟨.exited 1, "error: Concrete/A.lean: no such file"⟩ == .toolFailure
#guard lakeClass ⟨.exited 1, "error: /tmp/mi.lean: bad import 'ConcreteSpec.NoSuchControlModule'"⟩ == .answer 1
-- Lean resolving an import from the build's outputs, at a source position or not, is the tool's.
#guard lakeClass missingModule == .toolFailure
#guard lakeClass ⟨.exited 1, "/tmp/b.lean:1:0: error: object file '/x/A.olean' of module A does not exist"⟩ == .toolFailure
#guard lakeClass ⟨.exited 1, "error: Concrete/A.lean:1:0: unknown module prefix 'Foo'"⟩ == .toolFailure
#guard lakeClass ⟨.exited 1, "/tmp/c.lean:1:0: error: failed to read file '/x/A.olean', invalid header"⟩ == .toolFailure
#guard lakeClass lakeMissingWorkspace == .toolFailure
-- Answers: a status is the check's answer only when it reported it; Lake's or Lean's exit 1, a
-- helper's exception and a source error without a report are the tool's.
#guard answerClass (some "19\n") ⟨.exited 19, ""⟩ == .answer 19 && answerClass (some "1\n") ⟨.exited 1, ""⟩ == .answer 1
#guard answerClass (some "20\n") ⟨.exited 20, ""⟩ == .answer 20 && answerClass (some "0\n") ⟨.exited 0, ""⟩ == .ok
#guard answerClass none lakeMissingWorkspace == .toolFailure && answerClass none missingModule == .toolFailure
#guard answerClass none helperException == .toolFailure && answerClass none sourceError == .toolFailure
#guard answerClass none ⟨.exited 0, ""⟩ == .toolFailure && answerClass (some "1\n") ⟨.exited 137, ""⟩ == .toolFailure
#guard answerClass (some "1") ⟨.exited 1, ""⟩ == .toolFailure && answerClass none ⟨.timedOut, ""⟩ == .timeout
-- Gates: a gate's 2 and 3 are incomplete.
#guard gateClass ⟨.exited 1, ""⟩ == .answer 1 && gateClass ⟨.exited 3, ""⟩ == .toolFailure &&
  gateClass ⟨.exited 2, ""⟩ == .toolFailure
-- A program's status is its observation only when the watchdog reports that it ran.
#guard programClass (some "exit 127\n") ⟨.exited 0, ""⟩ == .answer 127 && programClass (some "exit 0\n") ⟨.exited 0, ""⟩ == .ok
#guard programClass (some "launch-failed\n") ⟨.exited 0, ""⟩ == .toolFailure && programClass none ⟨.exited 0, ""⟩ == .toolFailure
#guard programClass (some "exit 127\n") ⟨.exited 2, ""⟩ == .toolFailure && programClass none ⟨.lost, ""⟩ == .timeout
#guard programClass (some "timeout\n") ⟨.exited 0, ""⟩ == .timeout && programClass (some "exit 07\n") ⟨.exited 0, ""⟩ == .toolFailure
-- A program's own signal is its observation 128+S; a signal the watchdog does not credit to the
-- program and a status its loader may have written are `interrupted`, never an observation.
#guard programClass (some "signal 6\n") ⟨.exited 0, ""⟩ == .answer 134 && programClass (some "signal 0\n") ⟨.exited 0, ""⟩ == .toolFailure
#guard programClass (some "interrupted 9\n") ⟨.exited 0, ""⟩ == .interrupted && programClass (some "loader 127\n") ⟨.exited 0, ""⟩ == .interrupted
#guard programClass (some "loader x\n") ⟨.exited 0, ""⟩ == .toolFailure && programClass (some "signal 6") ⟨.exited 0, ""⟩ == .toolFailure
#guard (ToolClass.interrupted).unfinished.isSome

-- The registry's reading of a shell file: site literals of its code only. A literal in a comment
-- (at the start of a line, after code, after `;`), in a quoted string or in a here-document is
-- not an invocation; one in a command substitution, quoted or not, is; `$#` and `${#a}` do not
-- start a comment.
#guard siteWords "  build tests:native-build \"$name\" x\n  bounded_tool -c y (dual:cli-answer)\n# GATE:NAME tests:" ==
  ["tests:native-build", "dual:cli-answer"]
#guard siteWords "# build tests:help\n  x=$# ${#a} tests:help # see dual:cli-answer\n" == ["tests:help"]
#guard siteWords "true;# tests:help\nprintf 'x tests:help'\necho \"a tests:help\" \\\"\nbuild tests:help\n" == ["tests:help"]
#guard siteWords "cat <<'EOF'\ntests:help\nEOF\ncat <<-X\n\ttests:help\n\tX\nread a <<<\"$x\"; build tests:help\n" == ["tests:help"]
#guard siteWords "x=\"$(bounded_tool tests:help \"q\")\" y=$(f (g) tests:native-build)\n" == ["tests:help", "tests:native-build"]

def key : Key := ⟨String.ofList (List.replicate 40 'a'), String.ofList (List.replicate 40 'b'),
  "x86_64-linux", String.ofList (List.replicate 64 'c')⟩

def row (verdict witness : String) (k : Key := key) (signature : String := "-") (id := "pristine")
    (extra : List String := []) : String :=
  "\t".intercalate ([id, verdict, k.commit, k.tree, k.host, k.tools, "pass", "pass", "-", "-",
    "pass", witness, signature] ++ extra)

def parsed (line : String) : Bool := (parseResult line).toOption.isSome

-- A well-formed row parses; an extra column, an unknown verdict form, a malformed seal field, a
-- kill without its signature and a signature on a verdict that is not a kill are refused.
#guard parsed (row "control ok" "same")
#guard !parsed (row "control ok" "same" (extra := ["x"]))
#guard !parsed (row "control okay" "same")
#guard !parsed ((row "control ok" "same").replace "\tpass\tpass\t" "\tmaybe\tpass\t")
#guard parsed (row "killed: build" "not run" (signature := "build: theorem t"))
#guard signatureForm "killed: seal + fixtures + rows (no witness change)" "seal: answer 1; fixtures: example : p; rows: differs r, check c"
#guard signatureForm "killed: seal + build" "seal: answer 1; build: theorem t, theorem u"
#guard !signatureForm "killed: build" "rows: differs r"
#guard !signatureForm "killed: rows (no witness change)" "rows: differs r; rows: check c"
#guard !signatureForm "killed: rows (no witness change)" "rows: bogus"
#guard !signatureForm "killed: rows + seal (no witness change)" "rows: differs r; seal: answer 1"
#guard !signatureForm "killed: seal + rows (no witness change)" "seal: answer 1"
#guard !signatureForm "killed: build (no witness change)" "build: theorem t"
#guard !signatureForm "killed: fixtures (no witness change)" "-"
#guard !signatureForm "INCOMPLETE: x" "build: theorem t"
#guard !parsed (row "killed: build" "not run")
#guard !parsed (row "control ok" "same" (signature := "build: theorem t"))

def f1 : Mutant := (mutants.find? (·.id == "F1-lit-255-as-254")).getD c2

def reusableRow (m : Mutant) (line : String) (k : Key := key) : Bool :=
  match parseResult line with
  | .ok r => reusable k m r
  | .error _ => false

-- Resume keeps a final row of the current key only: another commit (same tree, host and tools),
-- or an INCOMPLETE row, is rerun. A control is always rerun: its evidence is its witnesses' own
-- observations, which a row does not keep.
#guard reusableRow f1 (row "killed: build" "not run" (signature := "build: theorem t") (id := f1.id))
#guard !reusableRow f1 (row "killed: build" "not run" { key with commit := String.ofList (List.replicate 40 'd') }
  (signature := "build: theorem t") (id := f1.id))
#guard !reusableRow f1 (row "INCOMPLETE: seal: a tool failure" "?" (id := f1.id))
#guard !reusableRow pristine (row "control ok" "same")
#guard !reusableRow c2 (row "REFUSES A VALID PROGRAM (TOOL-FAILURE); no registered check fails" "chain: refused" (id := c2.id))

end Controls

/-- Control of `toolIdentity`: the CLI's environment inputs change the identity. Run by `--check`:
the identity with another `CONCRETE_NATIVE_TARGET`, and with `CONCRETE_NATIVE_POLICY` naming
files of different contents, must differ from the identity without them. -/
def toolIdentityControl (base : FilePath) : IO Bool := do
  let dir ← IO.FS.createTempDir
  try
    IO.FS.writeFile (dir / "a") "a\n"
    let plain ← toolIdentity base #[("CONCRETE_NATIVE_TARGET", some "x86_64-linux"), ("CONCRETE_NATIVE_POLICY", none)]
    let other ← toolIdentity base #[("CONCRETE_NATIVE_TARGET", some "aarch64-linux"), ("CONCRETE_NATIVE_POLICY", none)]
    let a ← toolIdentity base #[("CONCRETE_NATIVE_TARGET", some "x86_64-linux"), ("CONCRETE_NATIVE_POLICY", some (dir / "a").toString)]
    let a' ← toolIdentity base #[("CONCRETE_NATIVE_TARGET", some "x86_64-linux"), ("CONCRETE_NATIVE_POLICY", some (dir / "a").toString)]
    IO.FS.writeFile (dir / "a") "b\n"
    let b ← toolIdentity base #[("CONCRETE_NATIVE_TARGET", some "x86_64-linux"), ("CONCRETE_NATIVE_POLICY", some (dir / "a").toString)]
    return plain != other && plain != a && a == a' && a != b
  finally
    IO.FS.removeDirAll dir

/-- Control of `witnessRun` on real processes, run by `--check`: through the runner's own wrapper,
watchdog and classifier,
- a program that ran and exited 127 is its observation (`answer 127`): `fn main() -> u8 { return
  127; }`, built by the checkout's CLI (`.lake/build/bin/concrete`, which `lake build` makes);
- the same program killed by a signal the watchdog does not raise for a program's own fault
  (SIGKILL, as an out-of-memory killer or an operator would) is `interrupted`, and a program's own
  abort (SIGABRT) is its observation (`answer 134`);
- an executable that is absent never ran (`toolFailure`); a script that exits 127, which the
  watchdog cannot tell from its interpreter's absence, is the loader's (`interrupted`); on Linux,
  a copy of the host's (dynamically linked) `bash` with its C library's name changed to
  one that does not exist is the loader's too (`interrupted`; the built program is static), and the built program under a hard address-space limit below
  the 1024 MiB cap never ran (`toolFailure`): the watchdog cannot set the cap.
Each case's class is printed when it differs. -/
def launchControl (base : FilePath) : IO Bool := do
  let dir ← IO.FS.createTempDir
  try
    let slot := dir / "run"
    IO.FS.createDirAll (slot / "scripts/checks/lib")
    IO.FS.writeFile (slot / "scripts/checks/lib/bounded_exec.py") (← IO.FS.readFile (base / "scripts/checks/lib/bounded_exec.py"))
    IO.FS.writeFile (slot / "exits127") "#!/bin/sh\nexit 127\n"
    IO.FS.writeFile (slot / "killed") "#!/bin/sh\nkill -KILL $$\n"
    IO.FS.writeFile (slot / "aborts") "#!/bin/sh\nkill -ABRT $$\n"
    IO.FS.writeFile (slot / "exits127.con") "fn main() -> u8 { return 127; }\n"
    let linux := (← hostTarget base).endsWith "-linux"
    let prepared ← sh slot ("chmod +x exits127 killed aborts && " ++
      s!"{quote (base / ".lake/build/bin/concrete").toString} build exits127.con -o built >/dev/null && " ++
      (if linux then "b=$(readlink -f \"$(command -v bash)\") && sed 's/libc\\.so\\.6/libQ.so.6/g' \"$b\" >noloader && " ++
          "chmod +x noloader && ! cmp -s \"$b\" noloader"
        else "true"))
    if prepared.code != some 0 then
      IO.eprintln s!"launch control: the programs could not be prepared: {clip 300 prepared.out}"
      return false
    let x := Exec.real base none
    let limited : Exec := { x with
      run := fun site cwd secs grace script env => x.run site cwd secs grace ("ulimit -v 600000 && " ++ script) env }
    let cases : List (String × Exec × String × ToolClass) :=
      [("absent", x, "absent.exe", .toolFailure), ("built exit 127", x, "built/llvm.exe", .answer 127),
        ("SIGKILL", x, "killed", .interrupted), ("SIGABRT", x, "aborts", .answer 134),
        ("script exit 127", x, "exits127", .interrupted)] ++
      (if linux then [("missing C library", x, "noloader", .interrupted),
        ("hard limit below the cap", limited, "built/llvm.exe", .toolFailure)] else [])
    let mut ok := true
    for (what, exec, exe, expected) in cases do
      let (_, cls) ← witnessRun exec slot (slot / exe) (slot / "stderr")
      unless cls == expected do
        IO.eprintln s!"launch control {what}: {repr cls}, not {repr expected}"
        ok := false
    return ok
  finally
    IO.FS.removeDirAll dir

/-- Control of the build errors' attribution on real processes, run by `--check`: a scratch Lake
package whose `Concrete/Probe.lean` holds a theorem that builds (`good`), a `#check` of an unknown
name below it and a theorem whose proof fails (`bad`). Lake's own log of its failed build, read
through `parseBuild` (which runs `declaration_ranges.lean` at `runner:ranges`), credits the
failure to `theorem bad` alone: the `#check`'s error lies in the command's range, not in `good`'s,
whatever a line search above it would find. A second module, `Concrete/Second.lean`, fails in
`theorem alsoBad`, so the helper reads two files in one run. Returns the problem, if any. -/
def rangesControl (base : FilePath) : IO (Option String) := do
  let dir ← IO.FS.createTempDir
  try
    let pkg := dir / "probe"
    IO.FS.createDirAll (pkg / "Concrete")
    IO.FS.writeFile (pkg / "lakefile.toml") "name = \"probe\"\n\n[[lean_lib]]\nname = \"Concrete\"\n"
    IO.FS.writeFile (pkg / "Concrete/Probe.lean")
      "theorem good : True := trivial\n#check missingName\ntheorem bad : 1 = 2 := by\n  decide\n"
    IO.FS.writeFile (pkg / "Concrete/Second.lean") "theorem alsoBad : 2 = 3 := by\n  decide\n"
    let x := Exec.real base none
    let built ← x.run "control" pkg 600 60 "lake build Concrete.Probe Concrete.Second" #[]
    if built.code == some 0 then return some "the probe built"
    match ← parseBuild x base pkg 600 built.out with
    | .error why => return some why
    | .ok (_, errors) =>
      let found := errors.map fun e => s!"{e.kind} {e.decl}"
      let killed := ((theoremKill errors).getD []).mergeSort
      if killed == ["theorem alsoBad", "theorem bad"] && found.contains "command #check missingName" then return none
      return some s!"the errors are attributed as {found}"
  finally
    IO.FS.removeDirAll dir

/-- Control of the plants' trace validation on real processes, run by `--check`: the checkout's harness
(`validTrace`) accepts every observation of the plant controls (`Controls.plantCases`; an `INFRA` line
has none). Through `runPlant`, with that validation and every other process fake, each plant is caught on
its stated runs, and is `INCOMPLETE` because the harness refuses the observation when one thing changed:
in the run before the patch the LCB image's raw wait status, or in the run after it the LLVM image's, is 7
(death by signal 7, which neither stated ending is), or the LLVM image is absent from the run before it.
Returns the problem, if any. -/
def traceControl (base : FilePath) : IO (Option String) := do
  let dir ← IO.FS.createTempDir
  try
    let real := Exec.real base none
    let x : Exec := { real with
      run := fun site _ secs grace script env => real.run site base secs grace script env }
    let cases ← Controls.plantCases
    let recorded := (cases.flatMap fun c => [c.before, c.after]).filter (·.verdict != "INFRA")
    IO.FS.createDirAll (dir / "run")
    if let some why ← validTrace x (dir / "run") (dir / "traces") (recorded.map Controls.caseTrace).eraseDups then
      return some s!"the controls' observations: {why}"
    for (p, runs) in plants.zip (← Controls.statedRuns) do
      let (before, after) := (runs.before, runs.after)
      let stated := (Controls.caseTrace before, Controls.caseTrace after)
      let refused := "the harness refuses the recorded observation"
      for (label, wanted, traces) in [
          ("the stated runs", "CAUGHT", stated),
          ("wait status 7 before the patch", s!"INCOMPLETE: the case before the patch: {refused}",
            (s!"{before.build} lcb={Controls.imageTrace before.lcb (some "7")} llvm={Controls.imageTrace before.llvm}", stated.2)),
          ("wait status 7 after the patch", s!"INCOMPLETE: the case after the patch: {refused}",
            (stated.1, s!"{after.build} lcb={Controls.imageTrace after.lcb} llvm={Controls.imageTrace after.llvm (some "7")}")),
          ("no LLVM image before the patch", s!"INCOMPLETE: the case before the patch: {refused}",
            (s!"{before.build} lcb={Controls.imageTrace before.lcb}", stated.2))] do
        let v ← Controls.plantRun p before after none traces (some x)
        unless v.startsWith wanted do return some s!"{p.mutant.id}, {label}: `{v}`, not {wanted}"
    return none
  finally
    IO.FS.removeDirAll dir

/-! ## Driver -/

/-- The catalogue's file that no gate and no `lake build` runs: `--check` runs it, so a change to the
definitions it reads fails here instead of leaving it unusable. -/
def companions : List (String × String) := [
  ("the coverage of the accepted language",
    "lake env lean --run scripts/checks/compiler/row_coverage.lean")]

def check (base : FilePath) : IO UInt32 := do
  let mut bad := 0
  for p in plants do
    if hosts.any (p.mutant.patchesOn · |>.isEmpty) then IO.eprintln s!"{p.mutant.id}: a planted bug without a patch"; bad := bad + 1
  for m in mutants ++ [evaluatorBug] do
    if m.patches.isEmpty && m.hostPatches.isEmpty then continue
    -- Host patches name every supported host once, each with an edit: on every host the mutant
    -- plants its fault at the site that host's build runs.
    unless m.hostPatches.isEmpty || (m.hostPatches.map (·.1) == hosts && m.hostPatches.all (!·.2.isEmpty)) do
      IO.eprintln s!"{m.id}: host patches for {m.hostPatches.map (·.1)}, not an edit for each supported host {hosts}"; bad := bad + 1
    let on := if m.hostPatches.isEmpty then [hosts.headD ""] else hosts
    for h in on do
      let onHost := if m.hostPatches.isEmpty then "" else s!" on {h}"
      match ← patched base m h with
      | .error why => IO.eprintln s!"{m.id}{onHost}: {why}"; bad := bad + 1
      | .ok _ => IO.println s!"ok   {m.id}{onHost}: one site each in {", ".intercalate ((m.patchesOn h).map (·.file))}"
  let ids := mutants.map (·.id)
  unless ids.eraseDups.length == ids.length do
    IO.eprintln "two mutants share an id"; bad := bad + 1
  let controls := (mutants.filter (·.control.isSome)).length
  IO.println s!"{mutants.length - controls} mutants, {controls - 1} controls and the pristine control"
  let partition ← theoremBuildProblems base
  for p in partition do IO.eprintln s!"theorem build: {p}"
  if partition.isEmpty then
    IO.println s!"ok   every module of the library root is in the theorem build ({theoremModules.length} targets and the CLI) or one of {outsideTheoremBuild.length} named outside it"
  else bad := bad + 1
  match ← rootPartitionControl base with
  | none => IO.println "ok   a library-root import outside the theorem build and the list is reported, also behind a trailing block comment"
  | some why => IO.eprintln s!"the partition control failed: {why}"; bad := bad + 1
  let problems ← siteProblems base
  for p in problems do IO.eprintln p
  if problems.isEmpty then
    IO.println s!"ok   {toolSites.length} tool sites, each invoked once through the wrapper at its registered file"
  else bad := bad + 1
  if ← launchControl base then
    IO.println "ok   a witness program's status is read only when it ran and ended by itself (absent, exit 127, SIGKILL, SIGABRT, a missing loader input, a hard limit below the cap)"
  else
    IO.eprintln "the launch control failed: a program that never ran was read as an observation, or one that ran was not"; bad := bad + 1
  match ← rangesControl base with
  | none => IO.println "ok   a build error is a theorem's only inside the theorem's own Lean range (not a #check below another), with errors in two files"
  | some why => IO.eprintln s!"the ranges control failed: {why}"; bad := bad + 1
  match ← traceControl base with
  | none => IO.println "ok   the harness's trace validation accepts the plant controls' observations, and a plant whose observation it refuses (an inconsistent wait status, an absent image) is INCOMPLETE"
  | some why => IO.eprintln s!"the trace control failed: {why}"; bad := bad + 1
  if ← toolIdentityControl base then
    IO.println "ok   the tool identity changes with the CLI's environment inputs and the policy's contents"
  else
    IO.eprintln "the tool identity does not change with the CLI's environment inputs"; bad := bad + 1
  for (label, command) in companions do
    let r ← sh base command
    if r.code == some 0 then IO.println s!"ok   {label}: {tailLines 1 r.out}"
    else IO.eprintln s!"{label} fails:\n{tailLines 20 r.out}"; bad := bad + 1
  return if bad == 0 then 0 else 1

/-- The fault controls of the shell sites: for each site (all, or those named), its entry runs
from the checkout with `CONCRETE_TOOL_FAULT` naming it and `CONCRETE_TOOL_FAULT_KIND` its
registered failure (`ToolSite.fault`), which the site's own classifier classes, and must exit 3
(INCOMPLETE) with the gate's `tool-failed SITE` record in its output. A run that does not finish
within its bound, and a site this host's run does not reach (`ToolSite.host`), is neither a pass nor a
failure of the control (exit 2). The runner's own sites
are controlled when this file elaborates (`Controls.faultControls`). -/
def toolControls (base : FilePath) (names : List String) : IO UInt32 := do
  let shell := toolSites.filter (·.file != runnerFile)
  let unknown := names.filter fun n => !shell.any (·.site == n)
  unless unknown.isEmpty do
    IO.eprintln s!"not a shell tool site: {unknown}"; return 2
  let chosen := if names.isEmpty then shell else shell.filter (names.contains ·.site)
  let here ← hostTarget base
  let dir ← IO.FS.createTempDir
  let mut failed := 0
  let mut unfinished := 0
  try
    for t in chosen do
      if t.host.any (· != here) then
        IO.eprintln s!"INCOMPLETE {t.site}: {t.entry} reaches it only on {t.host.getD ""}"; unfinished := unfinished + 1
        continue
      let cwd := dir / "run"
      IO.FS.createDirAll cwd
      let r ← bounded base cwd 7200 60 s!"cd {quote base.toString} && exec {t.entry}"
        #[("CONCRETE_TOOL_FAULT", some t.site), ("CONCRETE_TOOL_FAULT_KIND", some t.fault.name)]
      match r.code with
      | none => IO.eprintln s!"INCOMPLETE {t.site}: {t.entry} did not finish"; unfinished := unfinished + 1
      | some code =>
        let recorded := (lines r.out).any fun l => l.trimAscii.toString.startsWith s!"tool-failed {t.site} "
        if code == 3 && recorded then IO.println s!"ok   {t.site}: an injected {t.fault.name} failure makes {t.entry} INCOMPLETE"
        else
          IO.eprintln s!"FAIL {t.site}: {t.entry} exited {code}{if recorded then "" else ", no tool-failed record"}"
          failed := failed + 1
  finally
    IO.FS.removeDirAll dir
  return if failed > 0 then 1 else if unfinished > 0 then 2 else 0

/-- A scratch worktree of the checkout at `rev`, created once and reused. `-f` because a runner that
cleans its checkout deletes the directory and leaves git's registration of it. -/
def worktree (base slot : FilePath) (rev : String) : IO Unit := do
  unless ← slot.pathExists do
    let r ← sh base s!"git worktree add -f -q --detach {quote slot.toString} {rev}"
    if r.code != some 0 then throw (IO.userError s!"git worktree add failed\n{r.out}")
  let r ← sh slot s!"git checkout -q -f --detach {rev}"
  if r.code != some 0 then throw (IO.userError s!"checkout of {rev} failed\n{r.out}")

partial def worker (x : Exec) (key : Key) (base slot out : FilePath) (queue : IO.Ref (List Mutant))
    (results : IO.Ref (List Verdict)) : IO Unit := do
  let next ← queue.modifyGet fun q => (q.head?, q.drop 1)
  let some m := next | return
  IO.println s!"start {m.id} in {slot}"
  let v ← try runMutant x base slot out m catch e =>
    pure { id := m.id, sealCheck := "?", build := "?", failing := [], errors := [toString e], rows := "?",
           witness := "?", verdict := "HARNESS ERROR" }
  IO.println s!"done  {m.id}: {v.verdict}"
  IO.FS.withFile (out / "results.tsv") .append fun h => h.putStr (tsvRow key v)
  results.modify (· ++ [v])
  worker x key base slot out queue results

/-- The variables `lake env` sets that would carry the checkout's build into the runner's
processes; the runner refuses to start when any is set. -/
def lakeEnvironment : List String := ["LAKE", "LEAN_PATH", "LEAN_SRC_PATH"]

/-- Whether the checkout's tracked files are `HEAD`'s; a run refuses to start otherwise. -/
def atHead (base : FilePath) : IO Bool := do
  let dirty ← sh base "git diff --quiet HEAD --"
  if dirty.code != some 0 then
    IO.eprintln "a tracked file differs from HEAD: commit it first (the worktrees measure HEAD)"
  return dirty.code == some 0

/-- `--enumeration`: run the plants named by `ids` (all if none), one at a time, at `HEAD`. Exit 0 when
every one is caught, 1 when one is not, 2 when one is incomplete or the run could not start. -/
def enumeration (base : FilePath) (ids : List String) : IO UInt32 := do
  if (← check base) != 0 then return 2
  let unknown := ids.filter fun i => !(plants.any (·.mutant.id == i))
  unless unknown.isEmpty do IO.eprintln s!"not a planted bug: {unknown}"; return 2
  unless ← atHead base do return 2
  let dir := base / ".lake/wrong-compiler"
  IO.FS.createDirAll dir
  let head ← sh base "git rev-parse HEAD"
  if head.code != some 0 then throw (IO.userError s!"git rev-parse failed\n{head.out}")
  let slot := dir / "slot1"
  worktree base slot head.out.trimAscii.toString
  let mut verdicts := []
  for p in plants.filter fun p => ids.isEmpty || ids.contains p.mutant.id do
    let began ← IO.monoMsNow
    let v ← runPlant (Exec.real base none) base slot (dir / "enumeration") p
    IO.println s!"{p.mutant.id}: {v}: case {p.case} of --tokens {p.tokens}, {p.route} route, {p.program.quote} ({((← IO.monoMsNow) - began) / 1000} s)"
    verdicts := v :: verdicts
  return if verdicts.any (·.startsWith "INCOMPLETE") then 2 else if verdicts.all (· == "CAUGHT") then 0 else 1

def main (args : List String) : IO UInt32 := do
  let base ← IO.currentDir
  for v in lakeEnvironment do
    if (← IO.getEnv v).isSome then
      IO.eprintln s!"{v} is set: run the runner with `lean --run`, not under `lake env`"; return 2
  match args with
  | ["--check"] => check base
  | "--tool-controls" :: names => toolControls base names
  | "--enumeration" :: ids => enumeration base ids
  | ["--list"] =>
    for m in mutants do
      let hostFiles := m.hostPatches.map fun (h, ps) => s!"{h}: {", ".intercalate (ps.map (·.file))}"
      IO.println s!"{m.id}\t{m.stage}\t{", ".intercalate (m.patches.map (·.file) ++ hostFiles)}\t{m.intent}\t{m.expected}"
    return 0
  | _ =>
    let rec options (jobs : Nat) (dir : FilePath) (resume : Bool) :
        List String → Except String (Nat × FilePath × Bool × List String)
      | "--jobs" :: n :: rest => match n.toNat? with
        | some k => if 1 ≤ k ∧ k ≤ 2 then options k dir resume rest else .error "--jobs is 1 or 2"
        | none => .error "--jobs takes a number"
      | "--out" :: d :: rest => options jobs d resume rest
      | "--resume" :: rest => options jobs dir true rest
      | ids => .ok (jobs, dir, resume, ids)
    let (jobs, dir, resume, ids) ← IO.ofExcept (options 2 (base / ".lake/wrong-compiler") false args)
    if (← check base) != 0 then return 2
    let unknown := ids.filter fun i => !(mutants.any (·.id == i))
    unless unknown.isEmpty do
      IO.eprintln s!"unknown mutants: {unknown}"; return 2
    let git (args : String) : IO String := do
      let r ← sh base s!"git {args}"
      if r.code != some 0 then throw (IO.userError s!"git {args} failed\n{r.out}")
      return r.out.trimAscii.toString
    unless ← atHead base do return 2
    let out := dir / "results"
    IO.FS.createDirAll out
    let kind ← match ← IO.getEnv "CONCRETE_TOOL_FAULT_KIND" with
      | none => pure FaultKind.missing
      | some k => match FaultKind.parse k with
        | some kind => pure kind
        | none => IO.eprintln s!"unknown CONCRETE_TOOL_FAULT_KIND {k}"; return 2
    let x := Exec.real base ((← IO.getEnv "CONCRETE_TOOL_FAULT").map (·, kind))
    let identity ← toolIdentity base
    IO.FS.writeFile (out / "tools.txt") identity
    let digest ← sh out "sha256sum tools.txt"
    let tools := (digest.out.take 64).toString
    unless digest.code == some 0 && lowerHex 64 tools do
      throw (IO.userError s!"sha256sum of the tool identity failed\n{digest.out}")
    IO.FS.rename (out / "tools.txt") (out / s!"tools-{tools}.txt")
    let key : Key := ⟨← git "rev-parse HEAD", ← git "rev-parse HEAD^{tree}", ← hostTarget base, tools⟩
    let table := out / "results.tsv"
    let previous ← if ← table.pathExists then readResults table
      else
        IO.FS.writeFile table resultsHeader
        pure []
    -- `--resume`: the latest row of each mutant, whatever its verdict, decides; the mutant is
    -- skipped only if that row is reusable (`reusable`).
    let keptIds := if !resume then [] else (mutants.filter fun m =>
      match (previous.filter (·.1.id == m.id)).getLast? with
      | some row => reusable key m row
      | none => false).map (·.id)
    -- The pristine control runs first and alone; the other controls run before the mutants, so
    -- a broken runner shows early.
    -- The named mutants run in the order named, all of them in the registry's.
    let named := if ids.isEmpty then mutants
      else ids.eraseDups.filterMap fun i => mutants.find? (·.id == i)
    let chosen := named.filter fun m => m.id != "pristine" && !keptIds.contains m.id
    let chosen := chosen.filter (·.control.isSome) ++ chosen.filter (·.control.isNone)
    let slots := (List.range jobs).map fun k => dir / s!"slot{k + 1}"
    for slot in slots do worktree base slot key.commit
    let results ← IO.mkRef ([] : List Verdict)
    let control ← IO.mkRef (mutants.filter (·.id == "pristine"))
    worker x key base (slots.headD (dir / "slot1")) out control results
    let some pristine := (← results.get).head? | return 2
    if pristine.verdict != "control ok" then
      IO.eprintln s!"the pristine control failed: {pristine.verdict}: {pristine.build} {pristine.rows} {pristine.witness}"
      return 2
    let queue ← IO.mkRef chosen
    let tasks ← slots.mapM fun slot => IO.asTask (worker x key base slot out queue results) .dedicated
    for t in tasks do
      match ← IO.wait t with
      | .ok () => pure ()
      | .error e => throw e
    let all ← results.get
    let isControl (v : Verdict) : Bool := mutants.any fun m => m.id == v.id && m.control.isSome
    let survivors := all.filter fun v => v.verdict.startsWith "SURVIVOR" && !isControl v
    let failedControls := all.filter (·.verdict.startsWith "CONTROL FAILED")
    for v in failedControls do IO.eprintln s!"control {v.id}: {v.verdict}"
    let refusals := all.filter fun v =>
      v.verdict.startsWith "REFUSES" && !isControl v
    IO.println s!"{all.length} run now, {keptIds.length} kept at commit {key.commit} (tree {key.tree}) on {key.host} with tools {key.tools}: {survivors.length} new survivors ({", ".intercalate (survivors.map (·.id))}), {refusals.length} refuse a valid program ({", ".intercalate (refusals.map (·.id))}); results in {table}"
    return if all.any (fun v => !final v.verdict) then 2 else 0

end WrongCompiler

def main (args : List String) : IO UInt32 := WrongCompiler.main args
