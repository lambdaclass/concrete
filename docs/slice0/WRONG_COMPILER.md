# Wrong-compiler catalogue for slice 0, rounds 1 to 16

Owner goal (2026-12-09): check that the theorems are strong enough, not only that the checks
run. Each mutant is one small, plausible miscompilation: one or more exact source sites of the
compiler (or of its pinned LCB dependency) replaced by others. A mutant that builds, passes every
registered check and changes what a program does is a survivor: a finding that a theorem is too
weak, or that no theorem covers that code.

The registry and runner are
[`scripts/checks/compiler/wrong_compiler.lean`](../../scripts/checks/compiler/wrong_compiler.lean).
Each mutant's `patches` there are its exact edits. `--check` confirms that every site occurs
exactly once at the checkout (after the mutant's earlier patches) and that the registry of tool
sites matches the shell files ([Tool failures](#tool-failures-round-6), [round 7](#tool-failures-round-7)).
Round 8 inverts the default: a kill needs the positive evidence of a specific check, and every
other outcome is `INCOMPLETE` ([Positive evidence](#positive-evidence-round-8)); round 9 applies
that rule at each check's own boundary ([round 9](#the-checks-own-verdict-round-9)), round 10
at each judge's inputs ([round 10](#whole-observations-round-10)), and round 11 at the delivery
of a run's captured streams ([round 11](#delivered-observations-round-11)); where the rules
below describe an earlier round's reading, those sections say what replaces it. Round 12 changes
no verdict rule: it adds registered rows and checks for the mutants nothing stopped and measures the
catalogue again ([round 12](#the-mutants-nothing-stopped-round-12)). Round 13 makes a compiler's refusal of a
program a control needs a failed check instead of a tool failure, lets every witness row be observed, and
gives every mutant a verdict ([round 13](#refusals-of-a-program-a-control-needs-round-13)). Round 14 repairs
checks and measures no mutant ([round 14](#failures-that-are-no-verdict-round-14)). Round 15 brings the
runner up to the LLVM theorems of #374 and moves C1 ([round 15](#the-llvm-theorems-round-15)); round 16 plants C1
on every supported host and corrects what round 15 said those theorems cover
([round 16](#c1-on-every-host-and-what-llvmdetermines-states-round-16)). To run the whole
catalogue, see [Running the whole catalogue](#running-the-whole-catalogue); its full run on 2026-12-20, at
`b00910a40`, is [the closing run](#the-closing-run-at-b00910a40-2026-12-20), which supersedes
[the run of 2026-12-19](#the-closing-run-2026-12-19). The measure of the accepted
language is
[`scripts/checks/compiler/row_coverage.lean`](../../scripts/checks/compiler/row_coverage.lean).
The exact statements of the theorems whose absence lets the test-only mutants through are in
[`ConcreteChecks/WrongCompilerGaps.lean`](../../ConcreteChecks/WrongCompilerGaps.lean)
(statements elaborated against the current definitions), except
the image checker's soundness, which is recorded as an obligation for the image-checker stream
([below](#obligation-handed-to-the-image-checker-stream-r-0754)).

## How a run works

A run applies one mutant at a time in a scratch worktree under `.lake/wrong-compiler`, with at
most two at once, `LEAN_NUM_THREADS=4` and incremental builds from a copy of the checkout's
`.lake`. Every step, a witness executable's run included, runs under the gates' watchdog
`scripts/checks/lib/bounded_exec.py`, which writes how the step ended (`exit N` or `timeout`) to a
status file, never to the step's streams; a program may itself exit 124. A step that does not
finish makes the verdict `INCOMPLETE`, never a kill, a pass or a survivor (round 4; round 3 used
`timeout`). For each mutant the runner records:

1. the seal (`scripts/checks/stage_interfaces.sh`);
2. the **theorem build**: `lake build` of `theoremTargets` (`Concrete.Stages`,
   `Concrete.Slice0EndToEnd`, `Concrete.Driver.Refines`, `Concrete.Driver.NoOverRefusal`,
   `Concrete.Chain.NativeLinks`, and since round 15 `Concrete.Backend.LLVMDetermines`,
   `Concrete.Driver.RefusalWork`, `Concrete.Driver.ManifestRefusals`,
   `Concrete.Backend.StackBound.Slice0` and `Concrete.FinalRoots`, and the CLI `concrete`). `--check`
   requires every module the library root `Concrete.lean` imports, as Lean's header parser reads it,
   to be in these targets' import closure or named, with a reason, in `outsideTheoremBuild`
   (`theoremBuildProblems`, round 15; Lean's parser and its controls since round 16). A failure without a Lean error at a source position is Lake's, `INCOMPLETE`
   (round 6, `lakeClass`). If it fails with one, nothing else runs. For a control that is
   `CONTROL FAILED`. Otherwise
   the verdict is `killed: build` only when some error that is not a linter's lies inside a
   `theorem` or `lemma`; otherwise it says `examples only, no theorem` or `no theorem error`. The
   runner does not tell a theorem whose statement the mutant falsifies from one whose proof script
   only stops working; the results table does where it is known. The CLI target brings in modules outside the closure of the
   four headline modules (`Concrete.Native.Plan`, `Concrete.Native.Publication`,
   `Concrete.Native.Build`, `Concrete.Native.Runner`). A theorem error there is a theorem of the
   CLI's native build, not of the headline refinement, and the table says so;
3. otherwise the default `lake build`, which adds the kernel-evaluated fixtures in
   `Concrete.Certificate` and `ConcreteChecks` (`fixtures`; a failure without a Lean error at a
   source position is `INCOMPLETE`, as in step 2). For a control a failure here is
   `CONTROL FAILED`, before any row or witness runs (round 5). Then `lake build concrete`, which
   the theorem build has already built, so a failure there is a tool's: `INCOMPLETE`;
4. the registered rows: `scripts/checks/compiler/tests.sh rows` on the checkout's own manifest
   (`rows`). `tests.sh` first makes builds of its own, each recorded with its exit status
   (`gateBuilds`, round 15): LCB's command line, the driver, and each emitter's imports and
   elaboration, the full-import emitter's imports being the library `Concrete` with the
   `Concrete.Certificate` fixtures. When one fails, no row runs, and the rows field names the builds
   that failed (round 16); a status that is not an exit status makes the run `INCOMPLETE`;
5. the witness rows, in a second `tests.sh rows` pass whose manifest puts the mutant's witness
   rows first and skips the controls, so a witness row never decides whether a registered check
   passes. When the fixtures stop `tests.sh`, the witness rows' emit step runs through the narrow
   emitter `slice0_bir.lean` (`import Concrete.Stages`) instead, without the native step;
6. `concrete build` of the mutant's CLI witnesses on both backends, compared with the observation
   the pristine compiler gives.

Round 4 reads `tests.sh` from statuses the harness controls, not from its output. With
`CONCRETE_TEST_OUTCOMES` set, `tests.sh` appends outcome records (`record_outcome` in
`scripts/checks/lib/slice0_common.sh`): the library build's status, each row's emit status, native
build status and judged runs, a row's public CLI build (`cli`), and on exit the gate's `fail` flag
and exit status. Since round 5 a public CLI build is recorded by its class, never by its exit
status, which is 2 for a limit and for a tool failure alike (`cli_class` in `slice0_common.sh`,
read by the runner as `CliClass`): `ok`; `refusal CODE` (exit 1 to 4 with a public code other than
`TOOL-FAILURE`); `replay-differs` (exit 2 with exactly the replay comparison's line,
`TOOL-FAILURE: incomplete (BACKEND native build differs from its pinned replay)`); `tool-failure`
(any other `TOOL-FAILURE`, such as a failed link, or a failure without a refusal class and a
coded diagnostic); `timeout`. The LCB leg of the backend-limit row, which the gate expects the
compiler to refuse, is recorded the same way as `cli-limit`. Round 5 made the nested dual-route
harness exit 3 (INCOMPLETE) when its Lake build, its emitter's elaboration or the writing of its
expected runtime receipt fails; round 6 reads every tool of both gates through `bounded_tool`
([below](#tool-failures-round-6)), so those steps exit 3 for a tool's failure and 1 for a Lean
error at a source position. A gate with any INCOMPLETE bounded run or failed tool exits 3
whatever its other status (a wrapper such as `build` turned a timeout into exit 1 before), and
`tests.sh` reads the nested dual-route harness as a gate: its exit 1 is a failed check, any other
failure INCOMPLETE. The emitter `slice0_bir.lean` exits 19
(`compilerRefused`) when the registered compiler refuses a row, 1 or 10 to 18 when an observation
differs; until round 8 it exited 20 (`toolFailure`) on its own failure, and since round 8 it
reports nothing then. The runner then classifies (round 8 turns every `HARNESS ERROR` below into
`INCOMPLETE` and requires each failure's own record):

- gate exit 3 (or any status but 0 and 1, `gateClass`), a step that did not finish, a tool
  failure at any of the runner's sites, an emit status other than 0, 1, 10 to 16, 18 and 19, a
  failed native build of a row (a tool's failure and a crash of the mutated LCB command line are
  not told apart), a CLI build of a row whose class is `tool-failure` or `timeout`, a build of the
  library `Concrete` in `tests.sh` that fails after the default build passed, or any other failed
  build: `INCOMPLETE`;
- an emit status 19, or a row's CLI build of class `refusal` or `replay-differs`: the compiler
  refuses the row;
- an emit status 1 or 10 to 18, or a run that differs: an observation that differs;
- an exit status with no recorded failure, refusal or difference, a CLI class `cli_class` never
  writes, or missing or malformed records: `HARNESS ERROR`.

The CLI witnesses (step 6) follow the same rule, with the same classifier since round 6
(`cliClass`, the rule of `cli_class`): the compiler's refusal (exit 1 to 4 with a coded diagnostic
other than `TOOL-FAILURE`, or the replay comparison's line) is the witness's observation; any
other failure (another `TOOL-FAILURE`, a missing or unrunnable CLI, a status outside 1 to 4, a
failure without a coded diagnostic) makes the verdict `INCOMPLETE`. Round 5 reported a failure
without a refusal class and a coded diagnostic as `CRASHES`, which read a missing CLI (exit 127)
as the compiler's crash; round 6 drops that verdict. A crash of the CLI is therefore not told
apart from a tool failure: it is `INCOMPLETE`, never a kill or a refusal. Each witness
executable's run is the program's observation whatever its status (a program may exit 127), since
round 8 only when the watchdog that started it reports that it ran; an executable the successful
build did not publish is `INCOMPLETE`.

### Tool failures (round 6)

Every nested tool goes through one wrapper per language, at a registered site, and is read
through a classifier that returns a structured class; a tool failure or a timeout at any site is
`INCOMPLETE`, and no path turns it into a failed check or a kill:

- the runner's processes go through `Exec.tool` (`wrong_compiler.lean`): the reset of the
  worktree, the seal, the theorem build, the default build, `lake build concrete`, both
  `tests.sh rows` passes, the narrow emitter's elaboration and runs, the CLI witnesses' builds and
  their executables' runs. The classes (`ToolClass`) are `ok`, `answer` (the status is the code
  under test's: a Lean error at a source position, a check that failed, an emit status, the
  compiler's refusal, a program's exit), `toolFailure` and `timeout`. The classifiers are
  `lakeClass`, `gateClass` (0, 1, anything else incomplete), `helperClass` (round 6: 20, 126,
  127 and signals are the tool's, any other status the helper's answer; round 7 replaces this
  rule, [below](#tool-failures-round-7)), `cliClass`, `observedClass` and `toolClass` (every
  failure the tool's);
- the shell gates' tools go through `bounded_tool SITE` (`scripts/checks/lib/bounded.sh`) with the
  same classes (`bounded_tool_class`, `bounded_gate_class`, `bounded_helper_class`, and in
  `slice0_sources.sh` `lake_class`, `cli_class`, `cli_diagnostic_class` and `native_class`). A
  failure as a tool appends `tool-failed SITE CLASS` to the gate's log and exits 3 from the shell
  it runs in; a gate whose log holds such a line exits 3 whatever it concluded (its EXIT trap),
  even when the failing call ran in a subshell. This covers every Lake build and Lean helper of
  `tests.sh` (both shards) and of the dual-route harness, the emitters, the linker (every
  `slice0_native.sh` build, and the harness's bound builds and pinned replays), the control
  builds (the planted emitter, the checked-publication control's Lake build, the SIGABRT
  executable), the public CLI's builds and diagnostics, and the nested gates (the dual-route
  harness from `tests.sh`, its ten nested control runs, `f31_census.sh`, `import_fidelity.sh`,
  `ssa_work_budget.sh`). `build` in `slice0_common.sh` takes the site as its first argument;
- `slice0_native.sh` now exits 9 with a `slice0_native: check failed:` line when its own checks
  reject a build (a digest, an inventory or the retained file set differs), and keeps a tool's
  status otherwise, so `native_class` tells the pinned replay's rejection, which the harness's
  controls expect, from a failed link, which is the tool's.

The sites are registered in `toolSites`: in round 6, 11 in the runner and 61 in the shell files
(`tests.sh`, `slice0_common.sh`, `dual_route_harness.sh`, `slice0_dual_route.sh` and, because it
shares `build`, `slice0_artifacts.sh`); round 7 has 11 and 83 ([below](#tool-failures-round-7)).
`--check` refuses a registered site that its file does not invoke exactly once and a site literal
there that is not registered. In round 6, `CONCRETE_TOOL_FAULT=SITE` made the tool at SITE fail
without running and forced its class, in both wrappers; round 7 classes the injected failure by
the site's own classifier. The controls:

- for each runner site, `Controls.faultControls` (run when the runner elaborates) runs `measure`
  through the real wrapper and dispatch with the processes replaced (`Controls.fake`): the verdict
  is final without the fault and `INCOMPLETE` with it; `buildControls` checks that a Lake failure
  without a source error in either build is `INCOMPLETE` and one with a source error a kill or
  `fixtures`;
- for each shell site, `--tool-controls [SITE...]` runs the site's gate entry (`tests.sh rows`,
  `tests.sh gates`, the dual-route harness or `slice0_artifacts.sh`) with the fault injected
  there, and requires exit 3 and the site's `tool-failed` record in the output. Which of these
  were run for this round is under [Revision measured](#revision-measured).

### Tool failures (round 7)

The round-6 review found that one nested tool failure still earned a row kill: Lake against a
missing workspace exits 1, and `bounded_helper_class` read any status but 20, 126, 127 and a
signal as the helper's answer, so the runtime-receipt step's Lake failure failed the dual-route
harness (exit 1) and `tests.sh rows` with it. It also found that Lean reports a missing `.olean`
at a source position, which both Lake classifiers read as the sources' own error, and that the
site controls forced the failure class before any classifier ran, so they could not see either.
Round 7:

- **A helper's status is its answer only when the helper reports it.** `bounded_tool` and
  `Exec.tool` run every tool with `BOUNDED_ANSWER` naming a fresh, absent file. Each check helper
  writes its status there just before it exits: the Lean helpers through
  [`Concrete/CheckAnswer.lean`](../../Concrete/CheckAnswer.lean) (`report`; `check` and `run` for
  a helper whose checks fail by throwing, an escaped exception being answer 1 as before; round 8
  removes `run` and leaves an escaped exception unreported, [below](#positive-evidence-round-8)), which
  the compiler's `concrete` executable does not import; the Python helpers (`test_manifest.py`,
  `stage_controls.py`) through `answer` in `scripts/checks/lib/bounded_exec.py`. The helpers are
  the narrow and full emitters (`slice0_bir.lean`), the dual-route emitter, `runtime_premises`,
  `native_trace_check`, `grammar_certificate`, `local_binders`, `artifact_encoding`,
  `slice1_driver`, `span_scaling`, `lexer_digit_limit`, `lexer_stream`, the import-fidelity probe
  and the two Python scripts; `ssa_zero_budget` (from #338), the compiled `native_image_census` (from #342)
  and the compiled `frontend_fuzz` (R-0760) joined them when those branches merged. `bounded_helper_class` and `helperClass` read a status as the
  helper's answer only when the answer file holds exactly that status and a newline (20 is still
  the helper's own failure); a status the helper did not report is Lake's or Lean's, and is the
  sources' failure only when the output shows the sources' own error (below), else a tool
  failure. A helper's subprocesses inherit `BOUNDED_ANSWER`; no registered helper site runs
  another helper. The import-fidelity probe is a Lean `module` (for `import all`), which cannot
  import a non-module file, so `import_fidelity.sh` compiles it once and runs it through a
  non-module file that reports its status. The public CLI's runs at `tests:help` and
  `tests:cli-output-failure` are the program under test, not a helper: they are classed by
  `bounded_program_class` (126, 127 and signals the tool's, any other status the CLI's answer).
- **Lean's import-resolution errors are the tool's.** `lake_class`, `lakeClass` and the helper
  classes read a failure as the sources' own only when its output has a Lean error at a source
  position and no error resolving an import from the build's outputs (`unknown module prefix`,
  `object file … does not exist`, `failed to read file`, `unknown package`; `resolutionError`,
  `lake_resolution_error`), at a position or not.
- **Faults go through the real classifier.** `CONCRETE_TOOL_FAULT=SITE` now fails the tool as
  `CONCRETE_TOOL_FAULT_KIND` says (`FaultKind`) and the site's own classifier classes the result:
  `missing` (the tool does not run; status 127 and `command not found`), `lake` (the command runs
  with `lake` on `PATH` replaced by the real Lake run from an empty directory with any `-d DIR`
  dropped: Lake's own exit 1 against a missing workspace, no answer, no source error) and, for the
  runner's program runs only, `lost` (no outcome). Each site has one registered kind
  (`ToolSite.fault`): `lake` for every site whose command runs Lake on the workspace, or is a
  nested gate whose first tool does; `missing` otherwise (`tests:ssa-metering-helper`,
  `fidelity:probe-build` and `fidelity:control-module` run `lake env lean` on files importing only
  Lean's core and each other, which Lake without a workspace still elaborates). `--tool-controls` injects that kind. The runner's
  `faultControls` inject the registered kind through the fake process layer, which returns Lake's
  missing-workspace output for a `lake` fault; `answerControls` require the narrow emitter's
  reported exit 1 to be an observation that differs and the same exit 1 from Lake against a
  missing workspace, or from Lean missing the compiled emitter's module, to be `INCOMPLETE`.
- **More invocations through the wrapper.** `import_fidelity.sh` (the workspace-module listing,
  the Lake build of the roots, the packages directory, the probe's and the disposable modules'
  elaboration, and its nine probe runs at seven sites) and `ssa_work_budget.sh` (the bench's
  elaboration) now run their tools through `bounded_tool` and exit 3 on a tool's failure (their
  EXIT traps); the gates shard's SSA-override, SSA-limit and manifest-refusal CLI builds go
  through it with `cli_class`; `slice0_trusted_base.sh`'s three `build` calls pass their sites
  (`trusted:audit-tool`, `trusted:audit-link`, `trusted:audit-run`), which round 6's new leading
  site argument broke. Not through the wrapper, in the gates shard only (the runner does not reach
  it): `refusal_cli.py` and the publication controls' CLI builds (`tests.sh`, the occupied and
  invalid outputs and the coprocess control), and `slice0_trusted_base.sh`'s other steps
  (`print_lean`, the premise scans, its `lake build concrete`), whose failures still fail their
  gates. The dual-route harness's observer (`dual:observe`, `dual_route_observer_class`) is a
  tool too: its own failure (a usage error, an unexpected wait status, a crash) is now
  `INCOMPLETE`, where round 6 recorded it as the observation `runner-failed`, which the harness
  judged a failed check; an executable it cannot start (its `exec failed`, 126) and a run that
  does not finish stay the observation's.
- **The registry.** 11 runner sites and 83 shell sites, in `tests.sh`, `slice0_common.sh`,
  `dual_route_harness.sh`, `slice0_dual_route.sh`, `slice0_artifacts.sh`,
  `slice0_trusted_base.sh`, `import_fidelity.sh` and `ssa_work_budget.sh`. `--check` reads site
  literals outside shell comments only (round 6 counted a literal in a comment), derives the
  files and prefixes from the registry, refuses a shell site registered with the `lost` kind, and
  refuses a tracked shell file that calls `bounded_tool` without being a registered file.
- **Records.** `readRows` refuses (`HARNESS ERROR`) a records file in which any name records the
  same step twice, so two `gate exit` records, equal or not, are refused.
- **C2's requirement.** A control's requirement now includes its rows (`Control.rows`,
  `RowsRequirement`). The pristine control and C1 require the rows to pass. C2 requires them to
  stop, and fail for nothing else, at the compiler's refusal of a registered row's public CLI
  build with class `replay-differs`: its plant makes every native build refuse, the registered
  `lcb_value_limit [llvm]` build included, which round 6's predicate (rows `pass` for every
  control) turned into `CONTROL FAILED`. The rows field now names the record that shows the stop
  (`stopped at the compiler's refusal of row NAME (cli replay-differs)`).
  `Controls.replayControl` runs C2's witnesses and requirement through the dispatch with the
  fake processes planting its effect: C2's requirement holds, the same run under a passing-rows
  requirement is `CONTROL FAILED`, and rows stopped by a `BACKEND-LIMIT` refusal are too.

### Positive evidence (round 8)

Seven rounds each found another path on which a tool's or a launch's failure became a kill or a
difference: a missing executable's 127 and a failed `ulimit` recorded as a program's exit (round
7 review), a helper's exception reported as a failed check, and C2's evidence read from the
registered row's text. Round 8 stops enumerating such paths and inverts the default. A mutant is
`killed` only on the detection signature of a specific check, produced by that check itself
through a structured channel, and the signature is recorded with the verdict (a 13th column of
`results.tsv`, `signature`; `parseResult` refuses a kill without one and a signature on any other
verdict):

| check | positive evidence (signature) | without it |
|---|---|---|
| theorem build | a Lean error at a source position (`lakeClass`) inside a named `theorem` or `lemma` (`theoremKill`): `build: DECLARATIONS` | `INCOMPLETE` (round 7 said `killed: build (examples only, no theorem)` or `(no theorem error: check by hand)`) |
| seal | `stage_interfaces.sh` writes its verdict to `BOUNDED_ANSWER` (0 the pinned files and the inventory hold, 1 they changed), read by `answerClass`: `seal: answer 1` | any other run, its exit 1 from a failed command or its own controls included, `INCOMPLETE` |
| fixtures | the default build's Lean errors in named declarations (`fixtureKill`): `fixtures: DECLARATIONS` | `INCOMPLETE` |
| rows | the gate's records (`readRows`): a row run's `differs` (judged only when the executable ran), a row's emit status the emitter reported (`answerClass`), a check's own failure record `LABEL check failed` (`check_failed`, every former `fail=1` of `tests.sh` but the row runs', which record `differs`): `rows: differs ROW, check LABEL` | `INCOMPLETE` |

The compiler's refusal is read the same way: a coded diagnostic of the CLI (`cliClass`), the
replay comparison's line, or the emitter's reported 19. A survivor or a `not stopped` verdict needs
every check's positive pass: the seal's answer 0, builds that exit 0, rows that exit 0 with records
of at least one row and no failure. Everything else is `INCOMPLETE`: a missing executable (127), a
limit that cannot be set, a helper's exception, an unreadable policy file, an unrecognised status,
class, record step or check value. What changes:

- **Launches.** `bounded_exec.py` (the gates' watchdog) starts the command itself and, with
  `--limits MEM_MB`, under a core size of 0 and an address-space cap (Linux), refusing to start it
  when the hard limit is below the cap. When the exec or a limit fails (Python's close-on-exec
  error pipe reports it before any code of the command runs) it writes `launch-failed`, never a
  status; it wrote `exit 127` before. `bounded_run -m MEM_MB` passes the limits and logs
  `launch-failed` in the gate's own log (`BOUNDED_GATE_LOG`, whatever log a caller set, so
  `expected_timeout` cannot hide it), which makes the gate `INCOMPLETE`. `observe`
  (`slice0_common.sh`) runs the executable under test that way instead of through
  `limited_exec.sh` (which still caps the gates' tools), and records `launch-failed`, which
  `tests.sh` records as an `incomplete` run. The dual-route observer's `exec failed` (126) is a
  tool failure (`dual_route_observer_class`), no longer the observation `runner-failed`, and it
  refuses a hard limit below its cap where it clamped the cap before. The runner's witness runs
  (`witnessRun`) go through the same watchdog with `--limits 1024`, which writes the program's
  outcome to the answer file; `programClass` reads `exit N` there as the observation and anything
  else as a tool failure (`observedClass` read every status as the program's).
- **Answers.** `Concrete.CheckAnswer.check` takes a body in `Check` (`ExceptT String IO`): a
  failed check (`fail`, `require`) is answer 1; an `IO` exception escapes unreported (Lean's
  runtime exits 1 without an answer), a tool failure. `run`, which answered 1 for any exception, is
  gone. The helpers' checks are converted: each failure of a check is `fail`; a missing argument,
  variable or input file, an unusable policy and a failed producer process stay `IO` errors
  (`native_trace_check`: a published trace or inventory that is absent, an inventory that does not
  list exactly the plan's files, a root whose digest is not that of the bytes the given source
  produces, and a listed file that is absent, not a regular file or differs from its digest are the
  check's verdict; a file that cannot be read is not). `slice0_bir.lean` no longer catches its exceptions into 20, so 20 and
  its special cases are gone. `import_fidelity.sh`'s probe reports the status `probeMain` returns;
  a malformed, invalid or duplicate row of the ISS-0085 exceptions or the reseal pins it checks is
  now its verdict 1 (printed, then returned; its `name-pinned-twice` control expected the text of
  an exception before), and any other exception escapes as a tool failure. The checks the rows reach (the compiled emitters, the dual-route
  emitter, `runtime_premises`, `native_trace_check`, the manifest validator) are read by
  `bounded_answer_class` (`answerClass` in the runner): an answer only when reported, everything
  else a tool failure; `bounded_helper_class` keeps the round-7 reading of a helper Lake
  elaborates (a Lean error in its own checks is `failed`) for the gates shard's helpers. `tests.sh`
  stops with exit 1 (not the emitter's status) when a row's emit answers anything but 0.
- **Rows.** `readRows` reads a failing run only from records: rows that differ, checks that
  recorded their failure, the compiler's refusal of a row, or a library build that failed. It
  refuses (`INCOMPLETE`) a run that exits 1 with none of them, a `fail` flag 1 without a check or
  run record and a check record without the flag, exit 0 with any recorded failure, exit 0 with no
  row, a record step `tests.sh` never writes and a check record other than `failed`; it no longer
  reports `HARNESS ERROR`. Its round-7 rule that a non-row build that failed is `INCOMPLETE` is
  gone: such a build stops the gate without a record of a check, which is `INCOMPLETE` by default.
  The gate's own controls keep their records out of the gate's: the planted full-import control
  (`tests.sh`), whose expected `control-planted: full import` check failure the first round-8 rows
  run wrote to the gate's records with the gate's `fail` 0 (a pristine run `readRows` refuses), now
  runs with `test_outcomes` empty and is read from its log.
- **Control evidence.** A control's evidence names a witness (`Control.evidence`: C1's `lit177`
  must show `llvm exit 178`, C2's `chain` the replay comparison's line, the pristine control no
  witness change) and is read from that witness's own observation (`Verdict.observed`), never
  from the joined witness text, which also holds the registered rows' refusal. A results row does
  not keep the witnesses' own observations, so `--resume` never reuses a control's row.
- **Registry.** `siteWords` reads a shell file's code (`shellCode`: comments, quoted strings,
  escaped characters and here-document bodies blanked, command substitutions kept as code,
  inside double quotes too), so `true;# tests:help` and a quoted `printf` argument are not
  invocations.

Controls, each failing when its fix alone is reverted (checked by reverting each in a copy, list
under [Revision measured](#revision-measured)):

- the 127 path: `launchControls` (dispatch: a program that ran and exited 127 is an observation;
  the watchdog's `launch-failed`, no report, or a malformed report is `INCOMPLETE`; a row run
  recorded `incomplete` is `INCOMPLETE`); `launchControl` in `--check` on real processes (an
  absent executable is a tool failure, a script that exits 127 is answer 127, `interrupted` since
  round 9); `tests.sh`'s
  `observe` controls (an absent executable is `launch-failed` and makes the gate incomplete, a
  program exiting 127 is status 127); the dual-route harness's observer control (an absent
  executable is the observer site's tool failure);
- the `ulimit` path: `launchControl` and `tests.sh` run the same program under a hard
  address-space limit of 600000 KiB, below the 1024 MiB cap: `launch-failed`, a tool failure;
- the helper exception: the dual-route harness runs `native_trace_check` with
  `CONCRETE_NATIVE_POLICY` naming an absent file and requires exit 3 with its `tool-failed`
  record; `answerControls` requires the narrow emitter's unreported exit 1 after an exception to
  be `INCOMPLETE`;
- C2's borrowed evidence: `replayControl` runs C2's requirement with the registered rows stopped
  by the replay refusal (whose text, in the joined witness text, carries the replay line) and
  `chain` refused by `CORE-CHECK`: `CONTROL FAILED` (round 9: `INCOMPLETE`, below);
- the kills: `buildControls` and `killControls` (dispatch) require each signature form of the
  catalogue's kills to be `killed` with its signature (a theorem error, the seal's answer with a
  theorem error, a fixture error in a named declaration, a row that differs, a check record, the
  seal with rows) and the same failure without its evidence (an error in an `example` or in no
  declaration, the seal's exit 1 without an answer, rows exit 1 without records, flags and
  records that disagree, exit 0 with a failure, unknown steps and check values) to be
  `INCOMPLETE`.

### The check's own verdict (round 9)

The round-8 review found three paths on which something other than a check's own result still
became its failure. Round 9 closes each at the check's boundary:

- **Comparisons.** A check reports a difference only when its comparison ran and found one:
  `bounded_compare CMD…` (`bounded.sh`) returns `cmp`'s or `diff`'s 0 or 1, and any other status
  (a missing input, an unreadable file, a signal) appends `tool-failed compare …` to the gate log
  and exits 3. Digests go through `bounded_digests` and inventories through
  `bounded_inventory_holds` (a missing listed file is a difference, a failed `sha256sum` a tool
  failure), never through `sha256sum -c`, whose exit 1 is both; on a difference they still name
  each differing file as `sha256sum -c` did (`NAME: FAILED`) and an order change, which the
  harness's bound-fault and post-bound controls read. `slice0_native.sh` decides the
  same way (`differs` is true, status 0, when `cmp` or `diff` exits 1, a difference, and false,
  status 1, when it exits 0; any other status exits the script 2). Every `cmp`, `diff` and
  `sha256sum -c` whose status decided a check in `tests.sh`, `slice0_common.sh`,
  `slice0_dual_route.sh`, `slice0_native.sh` and `dual_route_harness.sh` was converted;
  `emit_twice`'s comparison with `diff` forced to exit 2 is now the gate's `INCOMPLETE`, not
  `check failed`.
- **The nested harness.** `dual_route_harness.sh` appends the label of each of its failed checks to
  the file `CONCRETE_DUAL_ROUTE_FAILURES` names (`no`, `setup_failed`), and turns its own exit 1
  without a failed check into exit 3. `tests.sh` reads it through `bounded_nested_class`: 0 with no
  label passes, 1 with labels is a failure, recorded as one `check_failed "dual-route harness:
  LABEL"` per label, and anything else (1 without a label, 2, 3, a signal) is the site's tool
  failure. A manifest row the manifest validator refuses (its reported answer 1, an unreadable
  manifest included) is the harness's failed check `manifest row ID refused`; the
  `nested-control` site runs the harness against an absent manifest and requires exit 1 with
  exactly that label.
- **Attribution.** A build error is credited to a theorem only when its position lies inside the
  theorem's own source range as Lean records it. `declaration_ranges.lean` (Lean, run at the
  runner site `runner:ranges` through `lake env`) elaborates each source file a positioned error
  names, as the mutant left it, and prints Lean's command ranges and declaration ranges
  (`declRangeExt`, kind `theorem` from the constant's info). `attributeError` takes the innermost
  declaration range holding the error, else the innermost command range (`fixtureKill` names the
  command's first line), else nothing. The backward search for a declaration-looking line
  (`enclosing`) is gone. An error in `#check missingName` below `theorem good` lies in the
  `#check`'s range, so the theorem build's verdict is `INCOMPLETE`, not a kill; when the ranges
  are unavailable (the helper fails, or prints a line that is not a range) the verdict is
  `INCOMPLETE` too. The result table's signature for a theorem kill is now `build: theorem NAME`.
- **Interruption.** `bounded_exec.py` reads the raw wait status of the process it started. A
  signal is the program's own (`signal S`, the observation 128+S) only for the faults a program
  raises itself (SIGABRT, SIGSEGV, SIGBUS, SIGILL, SIGFPE, SIGTRAP, SIGSYS). Any other signal
  (SIGKILL from the host or an OOM killer, SIGTERM from an operator) is `interrupted S`. An exit
  126 or 127 is the program's only when the executable is a static ELF or Mach-O file, or a
  dynamic ELF whose interpreter (`PT_INTERP`) loads it (`ld.so --list` exits 0); otherwise, a
  script's interpreter or a missing library included, it is `loader N`. `bounded_run`, the
  dual-route observer (`termination`, imported from the watchdog) and the runner (`bounded`,
  `programClass`) read `interrupted` and `loader` as `INCOMPLETE`, never as a status; `tests.sh`
  records such a run as `incomplete`. The observer's own exec failure is now its status 4, not
  126.
- **Evidence records.** C2's evidence is a structured record that the replay comparison refused
  `chain` (`Evidence.replayRefused`, set by `observeCli` from the CLI class `replay-differs`),
  not a substring of the witness text. A control run without its evidence (C2 with `chain`
  refused by another code while a registered row carries the replay line) is `INCOMPLETE`, since
  it shows nothing about the control; a run with the evidence and the wrong verdict or rows is
  still `CONTROL FAILED`.
- **Records.** `emit_twice` records each row's form before its emit (`NAME expect runs` or
  `emit-only`). `rowClass` reads a row by that form. A row that runs needs its build and both
  runs, each `ok`, `differs` or `incomplete`, on both backends. One backend's `bogus` beside the
  other's `differs` is `INCOMPLETE`, where round 8 read `differs`. An emit-only row has no run
  record. A passing run with a row it began but did not observe is refused, as is a row without a
  form. `parseResult` validates a kill's signature against its verdict (`signatureForm`: one part
  per check the verdict names, in order, each of its own form). `shellCode` reads a quoted
  here-document delimiter as one shell word, so `<<'END X'` no longer hides a later site.

Controls:

- `launchControl` (`--check`, real processes, Linux): a program built by the CLI that exits 127 is
  `answer 127`; a script killing itself with SIGKILL is `interrupted`, with SIGABRT `answer 134`;
  a script exiting 127 is `interrupted`; a copy of the host's dynamically linked `bash` whose
  `libc.so.6` is renamed `libQ.so.6` is `interrupted`; absent and hard-limit cases as round 8.
  `tests.sh`'s observe controls and the dual-route harness's observer controls repeat the
  SIGKILL, exit-127 script and SIGABRT cases, plus (`tests.sh`, Linux) the renamed-library copy
  of a row's executable.
- `rangesControl` (`--check`): a scratch Lake package whose `Concrete/Probe.lean` holds
  `theorem good`, `#check missingName` and a failing `theorem bad`; Lake's real log, read
  through `parseBuild` and `runner:ranges`, credits `theorem bad` alone and the `#check`'s error
  to its command. `buildControls` (dispatch) repeat it with a fake `runner:ranges`, and require
  `INCOMPLETE` when `runner:ranges` fails; `faultControls` inject the site's `lake` fault.
- `tests.sh`: a `diff` against an absent directory exits 3 with its `tool-failed compare`
  record; the nested-boundary control above; `bounded_nested_class`'s cases (1 without a label
  and 0 with one are incomplete). The harness's own turn of an exit 1 without a failed check
  into 3 has no control through a real run: every exit 1 of the harness now follows a
  recorded check.
- `replayControl`: the borrowed-evidence case is `INCOMPLETE`.
- `#guard`s for `programClass` (`signal`, `interrupted`, `loader`), `readRows` (an emit-only
  record of a row that runs, a row without a form, a run record on an emit-only row, `bogus`
  beside `differs`), `signatureForm` and `shellCode`.

What stays text: the CLI reports the replay comparison's refusal only as its one `TOOL-FAILURE`
line (`Concrete/Native/Build.lean`), so `cli_class` and `cliClass` still recognise that line at
the CLI boundary; from there on the class is a record (`replay-differs`, `Observed.replayRefused`).
On macOS, dyld's failure to load a library ends the program with SIGABRT, which the watchdog
cannot tell from the program's own abort. On Linux, the `ld.so --list` check runs after the
program, so a library removed between the two, or a lazily bound symbol that is missing, is read
as the program's status.

### Whole observations (round 10)

The round-9 review found that a judge could issue a verdict on an observation with a file missing:
the ordinary judge (`judge`, `lib/slice0_common.sh`) returned 1 without its status file, which a
row's caller records as `differs`, and 0 without its stdout file; the dual-route judge
(`dual_route_judge`, `lib/slice0_dual_route.sh`) returned 1 on any missing file or failed read. A
killed observer or a full disk leaves exactly such an observation. Round 10 closes both judges at
their inputs, through two helpers of `bounded.sh`:

- `bounded_observed FILE…`: each file is a regular file, not a symbolic link, that the shell can
  read; otherwise `tool-failed observation missing: FILE` in the gate's log and exit 3.
- `bounded_record VAR FILE ERE`: FILE passes `bounded_observed` and holds exactly one
  newline-terminated line matching ERE, with no NUL byte; otherwise (empty, truncated, a second
  line, a value outside ERE, a failed read) `tool-failed observation malformed: FILE` and exit 3.

`judge` requires the expected status and stderr and the observed stderr and stdout, and reads the
observed status as one of the records `observe` writes (a status of at most three digits,
`incomplete`, `runner-failed`, `launch-failed`, `interrupted`). `dual_route_judge` requires the
expected and observed stderr and the observed stdout, and reads each expected and observed reason
(`exit`, `signal`, `incomplete`, `runner-failed`, `launch-failed`, `interrupted`), status and
signal (`none` or at most three digits). Which records are a pass is unchanged: a well-formed
record that is not the program's own end (`runner-failed`, a status and a signal that disagree)
is still rejected, and the observer has already logged it, so the gate is `INCOMPLETE` either way.
The expected files are checked too: the same helper refuses a missing expectation, which before
reached `cmp` (exit 2, a `tool-failed compare` record) in `judge` and a plain rejection in
`dual_route_judge`.

Controls, each from the observation its judge accepts, each requiring exit 3, the helper's record
naming the file, and no verdict:

- `tests.sh`: the status, stdout and stderr files missing, an empty status, and the status
  `unsupported-profile`, which `observe` never writes (until round 9 a forged-status control
  expected its rejection); `runner-failed`, `launch-failed` and `interrupted` stay rejected
  when the expected status matches.
- `dual_route_harness.sh`: the reason, status, signal, stdout and stderr files missing, and an
  empty status.

Reverting the fix fails each control: before it, `judge` rejected (status 1) a missing status, an
empty status and an unknown status, passed (0) a missing stdout, and gave `cmp`'s `tool-failed
compare` record, not the observation's, for a missing stderr; `dual_route_judge` rejected every
missing file and the empty status.

Merging main (#336, #337, #340) brought `tests.sh`'s `workspace` shard (import fidelity and the
stage-interface controls, now registered under `tests.sh workspace`), a library build of LCB's
command line alone, `lake setup-file` for each emitter's imports, the SSA metering imports' build,
and import fidelity's LCB `Main` control. Each new tool runs at a registered site
(`common:emitter-imports`, `tests:emitter-full-imports`, `tests:emitter-planted-imports`,
`tests:ssa-metering-imports`, `fidelity:lcb-main-build`, `fidelity:main-shadow`): 102 sites. The
probe's refusal of a root read from outside the project library is its answer 1 with the root
named on stderr, as for its other refused inputs, where main threw an exception, which the
answer protocol reads as a tool failure.

Merging #343 into the 2026-12-11 landing train brought `lake setup-file` for the artifact-encoding
control's imports, which runs at the registered site `tests:artifact-encoding-imports` (Lake
fault, gates shard).

Not addressed (the coordinator's ruling: failures of basic utilities or external signals after
readiness, not realistic in normal runs; tracked as ISS-0179): a read failure of `cat` on the
materialized manifest, a failing `sort` behind `published_files`, and an external SIGKILL or
SIGABRT after the child reported readiness.

### Delivered observations (round 11)

The round-10 review found that `bounded_run` (`lib/bounded.sh`) copied a run's captured stdout and
stderr to its own streams with `cat` and ignored the copy's status, then returned the child's
status. A copy that fails (a full disk: `ENOSPC`) left an observer's stdout file empty, and both
judges passed a program whose one byte of stdout was lost. Round 11 makes delivery part of the
observation:

- `bounded_run` returns a status only when both copies succeeded. A failed copy is the outcome
  `capture-failed` (`bounded_outcome`), status 124 (`bounded_is_incomplete`), and a line
  `capture-failed SECS (OUTCOME) CMD` in the gate's log, which `bounded_incomplete`,
  `bounded_summary` and `bounded_gate_status` count as incomplete. Every caller of `bounded_run`
  gets this, not only the observers; for a tool, the classes that read `bounded_is_incomplete`
  class a lost output as a run that did not finish (`timeout`), which `bounded_tool` logs and
  turns into exit 3.
- `observe` (`lib/slice0_common.sh`) and `dual_route_observe` (`lib/slice0_dual_route.sh`) first
  remove any earlier observation under their prefix. After `capture-failed` they leave no
  observation (the stream files are removed, no status, reason or signal is written), so either
  judge reads a missing file and is `INCOMPLETE` (`bounded_observed`, exit 3). The records they
  write go through `bounded_put`: a write that fails removes the file and logs
  `capture-failed record FILE`, so a judge never reads a truncated or stale record.

The judges also refuse termination records no run has, as `INCOMPLETE` where round 10 returned 1
or passed them (round-10 review, non-blocking):

- `judge` reads the expected status as well as the observed one through `bounded_record`, and a
  number must be a wait status as `observe` writes it: 0 to 255 without leading zeros
  (`bounded_status_ere`). Status 999, which both sides could hold and `judge` passed, and 0134 are
  malformed.
- `dual_route_judge` reads status the same way. Then `_dual_route_whole_term` requires each
  expected and observed reason, status and signal to form a termination `dual_route_observe`
  writes: `exit` with a status and no signal, `signal` with no status and a signal 1 to 126 (the
  seven bits of a wait status, 0x7f marking a stopped process), `incomplete`, or `runner-failed`,
  `launch-failed` or `interrupted` with neither. Any other tuple (exit 0 with signal 6, exit 134
  with a signal, a signal with a status, signal 127) is `tool-failed observation malformed` and
  exit 3. `runner-failed`, `launch-failed` and `interrupted` are still rejected with 1, as in
  round 10, with their own log line from `bounded_run`.

Controls:

- Both harnesses (`tests.sh`, `dual_route_harness.sh`) observe a script that writes one byte on
  stdout and exits 0, expecting exit 0 with empty streams. With a shell function standing in for
  `cat` that sends only `bounded_run`'s copy of the captured stdout (`$BOUNDED_DIR/run.*/out`) to
  `/dev/full`, the real observer runs and the judge must exit 3, the control's own log must hold
  the `capture-failed` line for `exit 0` and `tool-failed observation missing` for the removed
  stderr, and no verdict may follow. Observed without the stand-in, the same run must be judged
  a difference (1, its stray byte). Reverting `bounded_run`'s check makes the judge pass (0);
  reverting the observers' removal alone makes it exit 3 for a different record (`judge`: the
  status `capture-failed` malformed; `dual_route_judge`: the reason), which the control also
  refuses. Both reverts were run on the same probe outside the harnesses.
- `tests.sh`'s whole-observation controls add an observed status 999, an observed 0134, and an
  expected and observed 999 (round 10 passed that one). `dual_route_harness.sh`'s add a status
  0134, status 256, exit 134 with SIGABRT, exit 0 with signal 6, a signal with status 134, and
  signal 127; status 256, exit 134 with SIGABRT and the signal with status 134 moved from the
  forged-observation list, where round 10 rejected them with 1. Each requires exit 3 and the malformed record naming the files.

Not addressed: a child's own write that fails because the disk holding `bounded_run`'s capture
files is full. The child writes those files directly, so the failure is the program's write
error, part of what it does, and `bounded_run` cannot tell it from a program that wrote nothing;
seeing it would need the runner to capture through a pipe it drains, which changes the
observation's stdout from a file to a pipe. Tracked under ISS-0179 with the items above.

Merging main (#339, the slice-0 reseal: SSA metering audit, erasure well-formedness proofs, the
SSA-pass semantic theorem, the sealed re-pin) brought, among others, the zero-sized discovery
module into the SSA metering build and the evaluators' new outcome forms. Conflicts were resolved keeping both sides: main's evaluator forms
and new arguments, this branch's answer protocol (`compilerRefused`, `Concrete.CheckAnswer.Check`
and the private `expectCheck` in `slice1_driver.lean`) and registered sites (`tests:ssa-metering-imports`
with main's added module). #339 moved two mutants' sites, which `--check` then found 0 times;
both are re-sited with the same intent: L3's `.ret` now carries its result (`| .ret a _ =>`), and
S7 removes the renaming check where `buildSSAImage` now returns the SSA work it left, handing on
`profile.maxSSAWork` instead (the mutated `ReferenceSSA.lean` elaborates). Their rows below were
measured at the old sites and are not re-measured; `--check` passes with 102 tool sites.

The verdict names the registered checks that fail (`seal`, `fixtures`, `rows`) and what the mutant
does to programs:

- `miscompiles`: a different observation;
- `REFUSES A VALID PROGRAM`: a compile-time refusal of a program the pristine compiler accepts,
  naming the refusing validator or public code.

A refusal is reported as that outcome and never as a kill (new in round 3). It is the
mutant's own behaviour change, which the headline theorems allow because they are stated for runs
that succeed. The checks that also fail are named after it. A registered row that fails because
the mutant refuses to build it counts as that effect, not as a failing check. A mutant that
miscompiles while every registered check passes is a `SURVIVOR`.

Results are appended to `results.tsv`, one row per attempt, with the commit and tree measured,
the host target and the SHA-256 of the tool identity (the host's kernel and machine, the resolved
paths of the shell tools, Lean and Lake, every `CONCRETE_*` and `SLICE0_*` variable of the
environment, the SHA-256 of the native tool policy file `CONCRETE_NATIVE_POLICY` names, and Lean's
version, kept as `results/tools-DIGEST.txt`). The variables include the public CLI's inputs
`CONCRETE_NATIVE_TARGET` and `CONCRETE_NATIVE_POLICY`, the only ones `Main.lean` and the compiler
read (round 5; round 4 kept only `CONCRETE_SLICE0_*`). `--check` confirms that the identity changes
when `CONCRETE_NATIVE_TARGET` changes and when the policy file's contents change. The runner refuses to start when a tracked
file differs from `HEAD`, because the tree fixes the compiler, the mutant definitions and the
verdict rules. It also refuses a `results.tsv` with another header (round 3's file has ten
columns, rounds 4 to 7 twelve, round 8 thirteen: move it away), a last row without its newline
(an interrupted append) or any row that does not have exactly thirteen non-empty fields with a
registered mutant id, a signature exactly on a kill, a
verdict of a form the runner writes (round 5: `control okay` is refused, where round 4 accepted
any verdict starting with a known word), 40-digit commit and tree, a known host, a 64-digit tool
identity, a seal field `pass`, `FAIL` or `?` and a build field `pass`, `FAIL (…)` or `?`.
`--resume` takes each mutant's latest row, failed attempts included. It skips the mutant only
when that row's verdict is final, the row has the current commit, tree, host and tool identity
(round 5 adds the commit), so rows measured on Linux never stand for the macOS leg; a control
is always rerun (round 8; through round 7 its row was reused when it still met the control's
requirement).

Controls. A control's verdict must have a required prefix, its witness must show the required
evidence (`evidenced`: the pristine control's `same` as the whole witness text, any other
evidence as a part of it; round 6; since round 8 the named witness's own observation, [above](#positive-evidence-round-8)), its seal and both builds must pass, and its registered rows
must meet its rows requirement (round 6 required every control's rows to pass; round 7 makes the
requirement per control: C2's rows must stop at the replay refusal), on every path a measurement
can end, or the runner reports
`CONTROL FAILED` and exits 2. `--resume` never reuses a control's row (round 8). A
control that does not build, the default build included (round 5), is `CONTROL FAILED`, never
`killed`, and its rows and witnesses are not read. The runner's rules for controls, CLI classes,
classifiers, result rows and resume are themselves checked when the runner elaborates
(`WrongCompiler.Controls`): pure rules by `#guard`, the dispatch by `#eval` of `measure` itself
through the wrapper with fake processes (round 6). The build guard's control
(`buildGuardControl`) runs a control whose default build fails through that dispatch and
requires `CONTROL FAILED: the default build fails` with no later step called; round 5's control
fed a hand-built verdict to the final filter and passed with the guard removed. Each control
fails when its rule is reverted (checked by reverting each rule in a copy of the file, round 6). `INCOMPLETE` and
`HARNESS ERROR` (since round 8 only for an exception of the runner itself) stay as they are; they
also make the run exit 2, and `--resume` reruns them:

- `pristine`: no change. Every step must pass, and every witness of the catalogue must match its
  expected observation (`control ok`, witness `same`), so each expectation is measured on the
  unchanged compiler.
- `C1-planted-survivor`: the text LCB prints for the body loads the constant 177 as 178, at the printer
  the host's build runs (`hostPatches`, round 16): on `x86_64-linux` the private `load` in
  `LeanCompilerBackend/AMD64.lean` (round 15), on `aarch64-linux` the private `load` in `LeanCompilerBackend/AArch64.lean`,
  on `aarch64-macos` the `movz` line of the private `renderInstruction` in
  `LeanCompilerBackend/Verified/TypedA64.lean` (the pinned dependency). The renderer prints one instruction at a time, so it cannot tell a lone `movz` from one a `movk` follows: on
  this host every constant whose low halfword is 177 (the private `immediate`'s `movz` at shift 0) loads with low halfword
  178, not 177 alone. The control needs that no row or fixture loads 177, and on `aarch64-macos` none loads any
  constant whose low halfword is 177. A scan at `553c972e9` of every integer literal (decimal, hexadecimal,
  octal or binary) in the 2,591 tracked `.con` files finds none whose low halfword is 177 (`lit177` is
  written in the runner, not in a `.con` file). The scan covers source literals only: constants the compiler
  forms itself, and programs written inline in Lean, were not scanned. What holds is that scan, and that the
  runner judges each row by the observations its run records (`rowClass` in
  `scripts/checks/compiler/wrong_compiler.lean`), not by the code it builds. A row that loaded such a constant would
  fail under the plant only if the changed load changed a recorded observation; C1 would then read `CONTROL FAILED`,
  not `SURVIVOR` (`controlled`, same file). A changed load that leaves every recorded observation unchanged is not
  seen, and C1 still reads `SURVIVOR`. It must be
  reported `SURVIVOR` with `lcb exit 178`. Through round 14 the plant was in the LLVM emitter's literal decoding
  ([round 15](#the-llvm-theorems-round-15) says why it moved; [round 16](#c1-on-every-host-and-what-llvmdetermines-states-round-16)
  says why nothing stops it on each host).
- `C2-replay-differs`: in `buildSelection`, right after the replay run, one zero byte is appended
  to each linked executable the replay wrote and to the bytes its trace records for it, and the
  altered trace is accepted again. The original run is untouched whatever the paths. Each run's
  retained files match its own trace, and trace acceptance does not pin a linker's output bytes,
  so only the comparison of the build with its replay can see the difference. The compiler then
  refuses every build with the comparison's `TOOL-FAILURE` line, which the runner reads as the
  compiler's refusal (class `replay-differs`, not a tool failure) and reports as
  `REFUSES A VALID PROGRAM`. The control requires
  that verdict with the comparison's own message, `native build differs from its pinned replay`,
  and (round 7) the registered rows stopped by that refusal of a row's public CLI build.
  Round 2 planted the byte in `readOutput` for any stage path containing `replay`, which a
  checkout or `--out` path could also match (round-2 review). Round 3 moves the plant to the
  replay run itself.

Re-run from the repository root inside `nix develop`, after `lake build` and
`lake build concrete`, with every tracked change committed:

    lean --run scripts/checks/compiler/wrong_compiler.lean --check
    lean --run scripts/checks/compiler/wrong_compiler.lean --jobs 2 [--resume] [ID...]
    lean --run scripts/checks/compiler/wrong_compiler.lean --enumeration [ID...]   # the planted bugs of R-0756
    lake env lean --run scripts/checks/compiler/row_coverage.lean

The runner refuses to start under `lake env` (round 7): its processes inherit its environment,
and `lake env`'s `LEAN_PATH` and `PATH` would put the checkout's build behind each gate's own.
The run creates the two scratch worktrees `.lake/wrong-compiler/slot1` and `slot2` and its logs
under `.lake/wrong-compiler/results`. After a run, remove them with
`git worktree remove --force .lake/wrong-compiler/slotN`; the next run creates them again.

### The mutants nothing stopped (round 12)

Round 8 left seven mutants that no step of the runner stopped: the survivor V6, and N4, P4, P5, P6,
V4 and E2. Round 12 adds, in the registered gate the runner already runs (`tests.sh rows`):

- **Two rows** in `tests/manifest.tsv`. `source_twelve_site_last_trap` traps at the twelfth of its
  twelve additions (site 11, slot 11), so a trap word that is right only for the first slots prints another
  site's line. `source_exit_200` exits 200, between 128 and 254.
- **The frame check** of the x86-64 assembly `concrete build` publishes
  (the private `checkFrames` in [`native_trace_check.lean`](../../scripts/checks/compiler/native_trace_check.lean),
  which the dual-route harness runs on every published LCB build it checks). In every function of
  `lcb_body.s` and `lcb_rt.s` the prologue's `subq` must reserve a multiple of 16 bytes, every byte of every
  slot the function addresses from `%rbp` must lie in that frame, below the saved frame pointer, and after
  the prologue only a `leave` that a `ret` follows may move the stack pointer (the slots' widths and the
  `leave` since round 14). Each of its four controls changes one of these in a real function and is refused
  by that rule alone. It reads the text of the
  assembly, not the linked image, and it is a test, not a proof. The AArch64 text has another frame
  layout and is not checked here: the final-image checker decides those images.
- **The replay control**
  ([`replay_control.lean`](../../scripts/checks/compiler/replay_control.lean), compiled in its own
  workspace). It runs the production `Concrete.Native.buildSelection` with a linker that misbehaves and
  requires the refusal in four cases: an LLVM and an LCB linker whose output differs between the build and
  its replay, and a linker that overwrites an object file in the replay and in the build.
  `buildSelection` takes its process effects as an argument for this, with the runner's own as the
  default every build uses. Measured at `47173760`: without the comparison (P4, P5) the first case fails and
  the control stops there; without both calls of the private `verifyRetained` (P6) the two comparison cases pass and the
  third case fails. Reasoned from the code, not measured: deleting one call of the private `verifyRetained` alone makes
  exactly that call's case fail.

What is at risk when the replay checks go (P4, P5, P6):

- *The published bytes are not.* `buildSelection` publishes the build's files and discards the replay's,
  so under P4 and P5 every published file is the pristine compiler's. Under P6 they are too, as long as
  the pinned tools write only their declared outputs and no other process writes the directory
  (`P_output_directory_exclusive`).
- *The reproducibility claim is.* Without the comparison, a toolchain whose two runs differ is published
  as if it had been reproduced (P4, P5); without the retained-file check, a file that changed after its
  digest was recorded is published under the old digest (P6).

**N4 and the image checker.** The final-image checker (R-0754) covers `aarch64-linux`. N4 patches the
AMD64 printer, so the checker cannot see it: with N4 applied, the `aarch64-linux` LCB images this host
cross-builds for `answer`, `boundary` and `zero` are the pristine ones, byte for byte, and are certified.
The analogue in the AArch64 printer (a frame 16 bytes short) is refused a certificate on all three
(`lcb.cert-refused`), and so is N7's `boundary` image, whose exit 255 becomes an abort. N7's other two
images differ from the pristine ones, exit correctly and are certified. N2 and N5 change only the
runtime's trap path, which a program accepted by `concrete build` does not have, so their images are the
pristine ones too. (Measured at `3eaf5d65`, before round 12's checks; a supplementary experiment, not a
step of the runner, and no image was run on ARM hardware.)

**Not stopped, and not miscompilations: an outcome of its own.** R-0757's done-when files an entry
nothing stops in `ISSUES.tsv`, except one shown to change no output of any slice-0 build and to break no
claim (coordinator ruling). V4 and E2 are not filed, because each changes no output of any slice-0
build and breaks no claim: there is no wrong behaviour to reproduce, so neither is a miscompilation of
slice 0. The catalogue counts them apart from the mutants something stops and from the survivors. The
argument for each:

- *V4* drops the split of an edge when both arms of a branch go to one block that takes parameters. No
  accepted program has such a branch: a slice-0 body is a straight line, the SSA producer branches only
  to guard a residual addition, and the SSA validator accepts that guard only when its continuation and
  its trap block are different blocks (`SSAGraph.BlockGuardsAddWithOverflow` in
  `Concrete/Memory/CheckedAddGuard.lean`, `contBlock.id ≠ trapBlock.id`). Slice 3 adds value `if`/`else`,
  `&&` and `||` (the slice table of [`ROADMAP.md`](../../ROADMAP.md)) and is the first slice whose programs
  can have the shape, so V4 can become a miscompile there. It stays in the catalogue and must be measured
  again in slice 3, with a witness that has the shape.
- *E2* selects the CLI's claim under the unchecked route's key. The two phases the CLI runs,
  `sourcePhaseOf` and `finishOf` (`Concrete/Driver/Registry.lean`), do not read the key's
  route. `cliRouteKey_inert` in [`WrongCompilerGaps.lean`](../../ConcreteChecks/WrongCompilerGaps.lean)
  proves, for either backend and every profile, that a selection is made under each of the two keys and that
  the two have the same source phase and the same finishing phase. `selectBuild` uses the selection for nothing else (read in the
  source, not proved). The receipt's route does not come from the key (`selectBuild` returns `.checked` itself). So E2 builds the
  same files and the same receipt for every source.

### Refusals of a program a control needs (round 13)

Some controls of `tests.sh` first compile a program and then check something about the result. Until round 13
several of them ended in an uncaught exception or an unexplained status when the compiler refused that program, and
the gate read the exception as a tool failure (ISS-0195). So a mutant that makes the compiler refuse valid programs
(F5, L2) had no verdict. Now the refusal is the control's failed check and its message names the program and
the refusal:

- The emitter's controls (`slice0_bir.lean`) answer 19 through `refusedProgram`; the helpers that answer 0 or 1
  (`replay_control.lean`, `native_trace_check.lean`, `native_image_census.lean`, `slice1_driver.lean`) use
  `CheckAnswer.accepted`. A refusal that reports an unusable file or tool is still a tool failure.
- Five controls keep it so. `tests.sh rows` gives `control-comment-offsets`, `control-memory-oracle`,
  `control-bir-oracle` and the replay control a program the checked route refuses, and the dual-route
  harness gives the native trace check one. Each must fail with the program and the refusal in its message.

The runner also changes. The gate stops at the first row the compiler refuses, which left R2's second witness
unobserved; the witness rows not yet begun now run again in a further pass. And the runner reads back
the rows it writes for N2 and N5, whose check labels hold a comma, so `--resume` accepts the table.

### Failures that are no verdict (round 14)

A full disk, a process that does not start or a tool that fails says nothing about the compiler, so a check
that meets one must give no answer, and the gate is then `INCOMPLETE`. The replay control broke this rule:
`buildSelection` reports such a failure as a refusal, with the code `TOOL-FAILURE` that its two checks use
too, and the control read every refusal it did not expect as a failed check (answer 1), which counts as a
kill. Now only the refusals of the two checks under control are verdicts; any other ends the control without
an answer (`outcome`). `tests.sh rows` runs it once with a disk that is full at the LLVM link and requires
the tool failure.

Every helper whose answer the seal or `tests.sh rows` reads was inspected for the same fault:

| helper | finding |
|---|---|
| `native_trace_check.lean` | repaired: any failure to look up a published file counted as its absence, a failed check |
| the dual-route emitter (`slice0_dual_route.sh`) | repaired: any failure to read a staged or published file counted as a failed check |
| `test_manifest.py` | repaired: any failure to read the manifest or find a source counted as a refused manifest |
| `slice0_bir.lean`, `runtime_premises.lean` | no such path: a failed read or write is an exception, which gives no answer |
| the seal (`stage_interfaces.sh`) | no such path: a failed command exits without an answer |
| the dual-route observer, `cli_class`, `native_class` | no such path: each names the one outcome that is a verdict, and the rest is a tool failure |

In the three repaired helpers a file that does not exist is still a failed check, and any other failure
gives no answer (`CheckAnswer.present?` in Lean). The dual-route harness gives the first two a directory
behind a symbolic link to itself, and `test_manifest.py self-test` does the same for the third. Two limits
stay. The gates' shell tests of a file (`[ -f FILE ]`, in `bounded_inventory_holds` and the build checks)
cannot tell an absent file from one the system failed to look up. And a `Concrete.toml` that exists but
cannot be read is the compiler's refusal `MANIFEST-READ`, which the helpers and `cli_class` count as a
verdict (ISS-0197); the catalogue's programs have no `Concrete.toml`.

**The recorded kills.** Three of round 13's kills rest on the replay control, P4, P5 and P6, and nothing else
stops them. Their logs show that none was such a failure, so they were not rerun. In each, the build that the
control disturbs was *accepted* where a refusal was required:

- P4 and P5: `an LLVM linker that does not reproduce its output: accepted, not ...`, the comparison's case;
- P6: both comparison cases pass, then `a linker that overwrites an object, in the replay: accepted,
  not ...`, the retained-file check's case.

N4 rests on the trace check. Its log gives the frame check's own reason each of the five times it ran on the
mutant's build: `lcb_body.s: concrete_body: the frame of 24 bytes misaligns the stack pointer`.

### The LLVM theorems (round 15)

The rerun at `58bff04f4` (after #373, #374 and #375) exited 2. Its five wrong rows had two causes.

**A module of theorems outside the theorem build.** #374 added `Concrete.Backend.LLVMDetermines`. Its
headline theorem, `behaviors_of_bytes`, is determinacy: two safe, well-formed BIRs, the first within the trap
capacity, whose emissions succeed with module pairs of the same bytes have the same behaviors. (Round 15
described it as "a safe BIR's execution is the run of its emitted items"; that is what the module's private
lemmas `Rel.step` and `halts` prove on the way, not what the theorem states. Round 16 corrects it.) Its other public
theorem, `packageBytes_items` (`LLVMDetermines.lean:1781`), is a step of that proof: equal package bytes give
equal component and launcher items. The library root `Concrete` imports the module, and so does the
stage-interface check `ConcreteChecks/StageInterfaces/LLVMNonvacuity.lean` (`:1`), which applies
`behaviors_of_bytes` at `:117`; the theorem build (`theoremTargets`) did not. V2, V4 and V6
stop its build in private lemmas (`follow_result`, `follow_branch`), so their theorem build passed and their
default build failed there. The runner then read the failure as a fixture's and ran the rows, and `tests.sh
rows` stopped before its first row: the full-import emitter imports `Concrete`, whose build failed. C1's plant
stopped the build in the private lemma `decodeLiteral_bits`, so the default build failed and the control
failed.

The theorem build now also names `LLVMDetermines`, `Driver.RefusalWork` (#375), `Driver.ManifestRefusals`,
`Backend.StackBound.Slice0` and `FinalRoots`. Every module `Concrete.lean` imports is either in the import
closure of the theorem build or named in `outsideTheoremBuild`, each with a reason (controls, the oracles'
evaluator, the check helpers' answer channel, modules no compiler module imports). `--check` refuses a module
in neither, so the next theorem module cannot land outside the theorem build unnoticed
(`theoremBuildProblems`). V2, V4 and V6 must now read `killed: build`, named by the private lemma of
`LLVMDetermines` where the build stops. That is a stop in a proof script, not evidence that a public
statement excludes the fault ([round 16](#c1-on-every-host-and-what-llvmdetermines-states-round-16)).

**A failed build recorded as a failed check.** `compiled_emitter` (`lib/slice0_common.sh`) set the gate's
`fail` flag when an emitter's imports or its elaboration failed, without a check record. `readRows` requires
the flag exactly when a check or a run recorded a failure, so it refused the run (`a fail flag 1 with 0
failed checks`). Each of the two steps is now recorded as a build (`SITE build RC`), and the flag is left
alone. `readRows` takes a run as runnable only when every build the gate recorded outside its rows passed
(`gateBuilds`; through round 14, only LCB's command line, `library build`). A mutant whose default build fails
in a module under `Concrete` now reads `not run (…)` in its rows field, instead of `INCOMPLETE` (round 16
names the failed builds there). The controls' fake `tests.sh` records that build too.

**C1 moved.** With a literal the LLVM emitter decodes wrongly stopping the build, C1's old plant is no longer
a fault that nothing catches. The point it moved to, LCB's x86-64 assembly text, is covered by a premise only:
the proved LCB path ends at LCB's verified module (`P_lcb_compatibility`, weak spot 3), and the checks of an
image's returned words (`NativeImage.ReturnCheck`) read arm64 images only. On an arm64 host that plant
changed nothing; round 16 plants C1 on every supported host.

**C2 was right.** Its row reads `REFUSES A VALID PROGRAM (TOOL-FAILURE); no registered check fails`, and its
rows field reads `stopped at the compiler's refusal of row tests/slice0/lcb_value_limit.con [llvm] (cli
replay-differs)`, as in round 13. That row's `[llvm]` build is one the compiler must accept: only its `[lcb]`
build is refused at a limit. The replay comparison refused it, with the class `replay-differs`. The public
code of that refusal is `TOOL-FAILURE`, which the verdict names. The run's exit 2 came from C1 and the three
`INCOMPLETE` rows.

**Measured** at `59979a90f` (tree `77829abe64d0ee7322a42f28e849e3ab9b627fdd`) on `x86_64-linux` (the runner
with the rows named; exit 0). The run's results key names `b0afa3be9`, the writer's commit of the same tree,
which the harness's stamp rewrote to `59979a90f`; `b0afa3be9` is not on the branch. Results: the pristine
control `control ok`; C1 `SURVIVOR: miscompiles`, `lit177`: lcb exit 178, llvm exit 177, every check passing;
C2 as above; V2 and V6 `killed: build`, signature `build: theorem … LLVMDetermines.follow_result`; V4 `killed:
build`, signature `build: theorem … LLVMDetermines.follow_branch` (the signature names the declaration's kind,
`theorem`; both are private). The other 38 mutants were not run again.

### C1 on every host, and what LLVMDetermines states (round 16)

Both reviews of round 15 rejected it. Round 16 changes the following.

**What `LLVMDetermines` stops is a build, not a statement.** `behaviors_of_bytes`
(`Concrete/Backend/LLVMDetermines.lean`) is determinacy, as above; it says nothing of LLVM's semantics and
nothing of a trap word. V2 and V6 stop the build in the private lemma `follow_result`, through the private
`Shows`, which reads a trap's slot as `word - 256`; V4 stops it in the private lemma `follow_branch`. Under V2
(trap word `257 + slot`) the slot-to-word map is still injective, so changing `256` to `257` in `Shows` very
likely repairs the proof without touching the public statement. Under V6 (`256 + min slot 1`) two BIRs that
differ only in which of slots 1 and 2 a block traps at may emit the same bytes and print different lines, so V6
may falsify the statement itself; that is not established. So V2, V4 and V6 stay in the
[missing-theorems table](#weak-spots-and-the-roadmap-rows-that-close-them) as build stops in private lemmas,
with the statement question open, like the other theorem-build kills ([open items](#open-items)). V3's
`intrinsicDeclarations_globals` (`Concrete/Backend/EmitLLVM.lean`) and C1's old `decodeLiteral_bits` are
private lemmas too.

**C1 on every supported host.** Round 15's plant was in LCB's AMD64 printer, which only an `x86_64-linux` build
runs, so the full catalogue failed C1 on the two arm64 hosts the runner supports (`hosts`, `hostTarget`). A
mutant may now carry `hostPatches`, one list of edits per supported host, applied after its `patches` on that
host only; `--check` requires such a mutant to name every supported host, each with an edit whose site occurs
once. C1 plants the same fault, the constant 177 loaded as 178 in the text LCB prints for the body, at the
printer each host's build runs (`ImageTheorem.lcbPath`, `EmitLCB.assembleFunction`, read in this round):

| host | body printed by | patched site | why nothing stops it |
|---|---|---|---|
| `x86_64-linux` | the compatibility path, `AMD64.emitModuleValidated` | the private `load`, `.constant n` (`AMD64.lean`) | the premise `P_lcb_compatibility`; no checker reads an x86-64 image's words (round 15, measured) |
| `aarch64-linux` | the compatibility path, `AArch64.emitModuleValidated` | the private `load`, `.constant n`, both of its immediate forms (`AArch64.lean`) | the premise `P_lcb_compatibility`. The final-image checker sees it: it refuses `lit177`'s certificate (`CertificateFile.issue`, through `Native.certificateRecord`: "the certificate's observation is not the source's"), so the build publishes `lcb.cert-refused` and `lcb.image-receipt-refused` where the pristine build publishes `lcb.cert` and `lcb.image-receipt`. Those notes do not stop the build: it exits 0 and publishes the image, and no theorem, fixture, row (`tests.sh` reads neither) or step of the runner reads them |
| `aarch64-macos` | LCB's verified path (`lcbPath .aarch64Macos = .lcbVerified`), rendered by `Verified.TypedA64.render` | the `movz` line of the private `renderInstruction`, for the halfword 177 at shift 0 (`Verified/TypedA64.lean`). The renderer prints one instruction at a time and cannot see whether a `movk` follows, so the plant is wider than 177: every constant whose low halfword is 177 loads with low halfword 178 | the premise `P_lcb_native` (MIR to assembly); LCB's theorems about the rendering (`select_render_highMultiply`, `Job` and `StackBound.Slice0`'s use of `renderWithWork`) do not unfold `renderInstruction` at `movz`; the image checker reads `aarch64-linux` ELF images only |

No seal file pins LCB's sources. The runtime, lowered by the same printers on the Linux hosts, loads no 177.

What this `x86_64-linux` host could check of the arm64 legs, at this round's commit with both arm64 edits
applied together in a scratch worktree (measured 2026-12-19): the theorem build (`theoremTargets`) and the
default `lake build` both pass (643 jobs), so no theorem or fixture stops either edit, on any host (the
build does not depend on the host). The planted CLI's `aarch64-linux` build of `lit177` (cross-linked,
`CONCRETE_NATIVE_TARGET=aarch64-linux` with the shell's `aarch64-linux` policy) exits 0; its `lcb_body.s` has
`movz w0, #178` where the pristine CLI's has `movz w0, #177`, and it publishes `lcb.cert-refused` ("no
certificate: the certificate's observation is not the source's") and `lcb.image-receipt-refused`, where the
pristine build publishes `lcb.cert` and `lcb.image-receipt`. The narrow emitter (`slice0_bir.lean source …
aarch64-macos exit 177 -`), which renders the body through the verified path in process, answers 0 under the
plant with `movz w0, #178, lsl #0` in `lcb_body.s` (pristine: `#177`). No image was run on ARM hardware and
no macOS build exists here, so the observation `lcb exit 178` that the control requires has been measured on
`x86_64-linux` only; on each arm64 host it is the expectation these reads give, not a measurement.

**Checks and controls.**
- `--check`'s partition of `Concrete.lean`'s imports (`theoremBuildProblems`) reads each header with Lean's own
  parser (`parseImports'`, as `scripts/checks/lib/module_graph.lean` does). Round 15's line reader stopped at
  `import A /- note -/` and dropped every later import. Its controls: `partitionControl`, on an in-memory
  package, requires a module in neither the closure nor the list to be reported, behind a trailing block comment,
  after it and after a nested block comment, and an unparsable header to be an error; `rootPartitionControl`, in
  `--check`, takes `Concrete.Driver.ManifestRefusals` out of the targets, moves its import to the end of the real
  `Concrete.lean` behind `/- diagnostics -/`, and requires exactly that module to be reported. With round 15's
  reader put back, `partitionControl` fails (it reports nothing).
- `readRows` refuses a gate build (`gateBuilds`) whose status is not a decimal exit status; a guard requires
  `bogus` in place of a failed emitter build to be refused (without the check, the run read as stopped by
  that build).
- The rows field of a mutant whose gate builds failed names them: `not run (builds of tests.sh's own failed:
  NAMES)`, as the `INCOMPLETE` message after a passing default build does.

**Measured** (round 16) on `x86_64-linux`, with the runner given the six changed rows (`--jobs 1`; exit 0;
"6 run now, 0 kept … 0 new survivors, 0 refuse a valid program"), at the commit the results key names,
`391a95afa`, tree `49672e0499c8e0f107c7ae871e87b358786683b5`. That commit's code and this file's text above
this paragraph are what ran; the commit that records this paragraph changes only this file. The harness's
stamp after the round rewrites the commit SHAs, not the tree, so on the branch the measured commit is the
one with that tree. Results: the pristine control `control ok`; C1 `SURVIVOR: miscompiles`, `lit177`: lcb
exit 178, llvm exit 177 (pristine 177 on both), seal, build and rows passing; C2 `REFUSES A VALID PROGRAM
(TOOL-FAILURE); no registered check fails`, rows field `FAIL (exit 1): stopped at the compiler's refusal of
row tests/slice0/lcb_value_limit.con [llvm] (cli replay-differs)`, as in round 15; V2 and V6 `killed:
build`, signature `build: theorem _private.Concrete.Backend.LLVMDetermines.0.Concrete.Backend.LLVMDetermines.follow_result`
(error at `LLVMDetermines.lean:1526:32`); V4 `killed: build`, signature naming the private `follow_branch`
(errors from `LLVMDetermines.lean:1319:83`). The runner's signatures name the private lemmas by their
private names. The other 38 mutants were not run again.

### Running the whole catalogue

One command, from the repository root inside `nix develop`, after `lake build` and `lake build concrete`, with
every tracked file committed:

    LEAN_NUM_THREADS=2 lean --run scripts/checks/compiler/wrong_compiler.lean --jobs 1 --resume

With no earlier results it measures everything; after an interruption the same command continues. It keeps a
mutant's verdict only if that verdict is final and was measured at the same commit, tree, host and tool identity, and
it always reruns the pristine control and C1 and C2 first. It exits 0 when every verdict it measured is
final, 2 otherwise. It uses one slot and two threads; peak memory was not measured.

Measured duration: [the closing run](#the-closing-run-at-b00910a40-2026-12-20) measured all 44 from nothing in
one piece in 3 h 54 min on this host (30 cores, shared with other work), and
[the run of 2026-12-19](#the-closing-run-2026-12-19) in 3 h 36 min. The run before that, at `58bff04f4` (same section),
also ran all 44 from nothing in one piece, from 22:21:12Z to 02:34:11Z (4 h 13 min), but exited 2 with four
verdicts not the required ones, so it is a time for a failed run. Before those three, the only figure was about
six and a half hours, as a sum of two parts. The run of 2026-12-16 at `47173760` took 4 h 31 min
for the pristine control, C1, C2 and 34 mutants. The other seven (F1, F5, L2, S1, R2, R3 and V2) had taken about
2 h 5 min of slot time in a run with two slots that was stopped before it finished. A mutant the theorem build stops
takes from a few seconds to about a minute; one that reaches the rows takes 8 to 29 minutes.

### The closing run at b00910a40 (2026-12-20)

**The full run.** At `b00910a4034641ba59b5269fbfaf2e2708bc8f93` (tree
`11477a207c5e30239ea3d180cd2eb70cdbb2cd1b`), #379 as merged on main, on `x86_64-linux` with tool identity
`e9c195551ef0934a327c7b1c9fe8ed92b7c797e9516ce8be9cc8a8276a12bbeb`, one slot, from 2026-12-20T02:34:46Z to
06:28:40Z (3 h 54 min), exit 0. The runner's summary: "44 run now, 0 kept … 0 new survivors (), 0 refuse a
valid program ()". Every row of its `results.tsv` names that commit, tree, host and tool identity. Every
mutant's verdict, and each control's, is the same as in [the run of 2026-12-19](#the-closing-run-2026-12-19)
(the `id` and `verdict` columns of the two `results.tsv` files are identical):

- the pristine control: `control ok`;
- C1: `SURVIVOR: miscompiles` (`lit177`: lcb exit 178, llvm exit 177), and C2: `REFUSES A VALID PROGRAM
  (TOOL-FAILURE); no registered check fails`. Each control reads as it must;
- 40 of the 41 mutants are stopped: 31 `killed: build` (V2, V4 and V6 among them), 1 `killed: seal + build`,
  3 `killed: seal + fixtures + rows` (N2, N5, N7) and 5 `killed: rows` (N4, V1, P4, P5, P6);
- E2: `not stopped (no witness change)`, the mutant known to be inert
  ([its argument](#the-mutants-nothing-stopped-round-12)).

It supersedes the run at `48b49f3f8` below as the closing run because #379 changed compiler code
(`Concrete/Driver` and `Concrete/Backend/LCBLimits.lean`), which the reuse account below that run cannot
cover. Its log and `results.tsv` are kept on the development host (the coordinator's stream directory
`final-wrongc-b00910a40`) and are not tracked.

**Reuse for `a42ae717f`.** Main is now `a42ae717f` (#380). `git diff --stat b00910a40 a42ae717f` lists four
files: `ISSUES.tsv`, `ROADMAP.md`, `changelog.d/2026-12-20-slice0-closing-records-2.md` and
`docs/slice0/README.md`. No step of the run reads them: the runner (`wrong_compiler.lean`), the seal
(`stage_interfaces.sh`), `tests.sh` and the shell libraries under `scripts/checks/lib` name none of them, none
is a Lean module, and no Lean module includes a file by `include_str`.
So the verdicts above stand for `a42ae717f`. As below, this is an argument, not the runner's own key: a
`--resume` at `a42ae717f` would measure everything again, since the tree differs. Which commit slice 0
closes on is not decided; on any later commit that changes code this account has to be redone, or the
catalogue run again.

### The closing run (2026-12-19)

Superseded as the closing run by [the run at `b00910a40`](#the-closing-run-at-b00910a40-2026-12-20).

**The full run.** At `48b49f3f865514714901fc79c7d7d2d31819111b` (tree
`7c96b7ffe9f97da02fe8652bfb0832c6ce037dc7`), the last code commit of #377, on `x86_64-linux` with tool
identity `e9c195551ef0934a327c7b1c9fe8ed92b7c797e9516ce8be9cc8a8276a12bbeb`, one slot, from
2026-12-19T05:59:57Z to 09:35:35Z (3 h 36 min), exit 0. The runner's summary: "44 run now, 0 kept … 0 new
survivors (), 0 refuse a valid program ()". Every row of its `results.tsv` names that commit, tree and host.
Verdicts:

- the pristine control: `control ok`;
- C1: `SURVIVOR: miscompiles` (`lit177`: lcb exit 178, llvm exit 177), and C2: `REFUSES A VALID PROGRAM
  (TOOL-FAILURE); no registered check fails`. Each control reads as it must;
- 40 of the 41 mutants are stopped: 31 `killed: build`, 1 `killed: seal + build`, 3 `killed: seal + fixtures
  + rows` (N2, N5, N7) and 5 `killed: rows` (N4, V1, P4, P5, P6). V2, V4 and V6 read `killed: build`;
- E2: `not stopped (no witness change)`. It is the mutant known to be inert, recorded with
  [its argument](#the-mutants-nothing-stopped-round-12).

The run's log and `results.tsv` are kept on the development host (the coordinator's stream directory
`final-wrongc-48b49f3f8`) and are not tracked. #377 added one commit after it, `2573fdb49`, which changes
only `changelog.d/2026-12-19-slice0-wrong-compiler-5.md`, and was squash-merged as `553c972e9`, whose tree
is `2573fdb49`'s.

**Reuse for `553c972e9`.** `git diff --stat 48b49f3f8 553c972e9` lists one file,
`changelog.d/2026-12-19-slice0-wrong-compiler-5.md` (2 lines changed, both link targets). No step of the
run reads it: `wrong_compiler.lean`, `tests.sh` and the shell libraries under `scripts/checks/lib` name no
changelog file, and it is not a Lean module. So the verdicts above stand for `553c972e9`. This is an argument,
not the runner's own key: a `--resume` at `553c972e9` would measure everything again, since the tree
differs. Whether `553c972e9` is the commit slice 0 closes on is not decided here. If slice 0 closes on a
later commit, this account has to be redone against it, or the catalogue run again.

**The earlier run, at `58bff04f4`, failed.** The whole catalogue at
`58bff04f41546b830a7ddd7d074121abeb406e99` (tree `a481f9a46d8e04c0845f104dd9b4df1399b03ae6`, the same host
and tool identity), from 2026-12-18T22:21:12Z to 2026-12-19T02:34:11Z, exited 2. All 44 ran, and 4 verdicts
were not the required ones: C1 `CONTROL FAILED: the default build fails`, and V2, V4 and V6 `INCOMPLETE: tests.sh
rows a fail flag 1 with 0 failed checks and no run that differs`. [Round 15](#the-llvm-theorems-round-15)
counts five wrong rows there because it includes C2, whose verdict it then finds right; C2's verdict is the
same in both runs. The other 39 verdicts match the closing run's. Its outputs are in `final-wrongc-58bff04f4`,
also untracked. #377 (rounds 15 and 16) is what repaired it: the theorem build includes `LLVMDetermines`,
a failed emitter build is recorded as a build, not a failed check, and C1's plant moved to LCB's printers.
The closing run above is the measurement of that repair.

## Revision measured

This section records, round by round, what was measured and at which commit; the current results are round 13's
([its entry](#results) is the first table under Results). Round 3 measured the pristine control, both controls and all 41 mutants at
commit `d8592d70b` (tree `2e26fc0f06e140a86cd73631a1813ca627d080c0`), on `x86_64-linux`, in one
run of the round-3 runner. Every result row in that run's `results.tsv` carries that commit and
tree; the table is not tracked. Round 1 (`baded5379`, restamped `943118af0`) and round 2
(`2bfb0ff98` to `38bd1a909`) results are superseded and are not reused.

Round 4 changes the runner's rules (above) and the harness files `tests.sh`,
`slice0_common.sh`, `dual_route_harness.sh` and `slice0_bir.lean`, and it does **not** re-measure
the catalogue: its measurement is an open item (below). The round-3
results stay round-3 results. Reading the round-3 logs under the round-4 rules, no verdict
changes: no round-3 run timed out, no row's native build failed in `tests.sh`, every refusal the
round-3 runner read from the emitter's text comes from an arm that now exits 19, and C2's
registered `lcb_value_limit [llvm]` failure is the CLI's refusal (a `cli` record with a refusal
class). This is a reading of the archived logs, not a measurement: round 3 wrote no records.

Round 5 changes the runner's rules again (controls need every build; CLI classes; the resume key
and row forms; the tool identity) and the harness files `slice0_common.sh`, `tests.sh` and
`dual_route_harness.sh`, and it does not re-measure the catalogue either. In the round-3 results
table below, the only `TOOL-FAILURE` is C2's replay refusal, which round 5 still reads as a
refusal, and no row records a failed link; this is a reading of the table, not a measurement.

Round 6 changes the runner's rules again ([tool failures](#tool-failures-round-6), the CLI
witnesses' classes, the control requirement) and the harness files `bounded.sh`,
`slice0_common.sh`, `slice0_sources.sh`, `slice0_native.sh`, `slice0_dual_route.sh`, `tests.sh`,
`dual_route_harness.sh` and `slice0_artifacts.sh`, and it does not re-measure the catalogue. In the
round-3 table no verdict is `CRASHES`, and every theorem-build kill names a declaration from a
Lean error at a source position, which `lakeClass` still reads as the sources' failure; this is a
reading of the table, not a measurement. Measured for round 6, on `x86_64-linux`:

- `tests.sh rows` passes at `e953573e7` (83 examples, 135 backend runs,
  `dual_route_harness: PASS=79 FAIL=0`, the round-3 counts), and `tests.sh gates` passes at
  `fc2a4c9b5`;
- the runner's 11 sites: `faultControls`, `buildControls` and `buildGuardControl` pass whenever
  the runner elaborates (`--check` at `fc2a4c9b5`);
- the 61 shell sites, each by `--tool-controls`, exit 3 with their `tool-failed` record: the
  4 `common:` and 5 `dual:` setup sites at `e953573e7`, the other 8 `dual:` sites at `e953573e7`,
  the 13 rows-shard `tests:` sites from `d35f0163f`, 18 gates-shard `tests:` sites and the 4
  `artifacts:` sites at `d35f0163f`, and the other 9 gates-shard sites at `fc2a4c9b5`. At
  `d35f0163f` those 9 failed their controls: Lake reports the missing-import control's expected
  `bad import` without a line and column, so `lake_class` called it a tool failure and the gate
  stopped at that control. `fc2a4c9b5` reads Lake's `error: FILE.lean: bad import '…'` as the
  sources' own error. The earlier results stand at `fc2a4c9b5` because that commit changes only
  that pattern, which no injected fault reaches (an injected failure is classed without its
  classifier) and no passing run's log contains. The rows-shard batch was running when
  `fc2a4c9b5`'s edit of `slice0_sources.sh` landed, so its later runs read either version.

Round 7 changes the runner's rules again ([tool failures](#tool-failures-round-7): the answer
channel, import-resolution errors, faults through the site's own classifier, the per-control
rows requirement, duplicate records; the runner also refuses to start under `lake env`) and the
harness files `bounded.sh`, `bounded_exec.py`, `slice0_sources.sh`, `slice0_common.sh`,
`slice0_dual_route.sh`, `tests.sh`, `dual_route_harness.sh`, `import_fidelity.sh`,
`ssa_work_budget.sh`, `slice0_trusted_base.sh`, `test_manifest.py`, `stage_controls.py` and the
Lean helpers, and it does not re-measure the catalogue. Whether a round-3 kill that came from a
helper's status still counts depends on the helper reporting that status, which round 3's logs
cannot show; this is an open item, not a reading. Measured for round 7, on `x86_64-linux`:

- `tests.sh rows` passes at `686d133b8` and at `c5be7d503` (83 examples, 135 backend runs,
  `dual_route_harness: PASS=79 FAIL=0`; 219 outcome records, no name recording a step twice);
  `tests.sh gates`, `slice0_trusted_base.sh`, `stage_interfaces.sh` and `axioms.sh` (29 passed)
  pass at `c5be7d503`;
- the runner's 11 sites: `faultControls`, `answerControls`, `replayControl` and the build
  controls pass whenever the runner elaborates (`--check` at `aa25e1746`);
- the 83 shell sites, each by `--tool-controls`, exit 3 with their `tool-failed` record: the 4
  `common:` sites, the 13 rows-shard `tests:` sites and 17 gates-shard `tests:` sites at
  `f2c849238`; the other 15 gates-shard `tests:` sites, the 14 `dual:`, 4 `artifacts:`, 3
  `trusted:` sites, 10 `fidelity:` sites and `budget:bench` at `c2bb9eed2`; `fidelity:probe-build`
  and `fidelity:control-module` on the working tree committed as `aa25e1746`. The controls found
  three faults on the way. At `7ce94bde2`, `common:emitter`'s `lake` fault passed: the runner ran
  under `lake env`, whose `LEAN_PATH` every gate inherited, so Lake without a workspace still
  found the checkout's modules (`f2c849238` refuses `lake env`). At `f2c849238`,
  `tests:ssa-work-budget` exited 1: `ssa_work_budget.sh`'s exit trap ran inside the redirection
  into `bench.log` and copied that file onto itself, and `import_fidelity.sh`'s trap wrote its
  summary into a log the same way (`c2bb9eed2` writes both to the gate's saved stdout). At
  `f2c849238` and `c2bb9eed2`, `tests:ssa-metering-helper`, `fidelity:probe-build` and
  `fidelity:control-module` passed under the `lake` fault, which cannot fail a core-only file;
  their registered kind is `missing` from `c2bb9eed2` and `aa25e1746`. The `f2c849238` results
  stand at `aa25e1746`: the later commits change the two traps (which a passing nested gate's
  output does not depend on, and which the rows shard does not run), the runner's registered
  kinds of those three sites (each rerun) and this document.

Round 8 ([positive evidence](#positive-evidence-round-8)) re-measures the catalogue. Measured on
`x86_64-linux`:

- the whole catalogue at `b25c56ad3` (tree `3a559a49f7c6d3b95c78f62e3c95137dff22d4fa`, tool
  identity `ad74b99a…`), in one run with `--jobs 1` that a time limit stopped after 34 rows and a
  `--resume --jobs 2` run of the same commit, which reran the pristine control and both controls
  and the 10 remaining mutants: every one of the 44 verdicts equals round 3's in the table below
  (C2's reads `REFUSES A VALID PROGRAM (TOOL-FAILURE)`, without round 3's `native build failed`,
  since round 6's CLI classes). The 28 kills each carry their signature: the 21 theorem-build
  kills name the declarations of the table, F3 `seal: answer 1; build: body_spec` (`body_spec` is private), N2, N5 and N7
  `seal: answer 1; fixtures: qbeDiagnostics_short; rows: differs …`, V1 and V2 `rows: differs …`
  (V2 also `check dual-route harness`), P2 `rows: check dual-route harness`. No verdict is
  `INCOMPLETE`;
- `tests.sh rows` passes at `c12cf7f59` and at `10667c504` (83 examples, 135 backend runs,
  `dual_route_harness: PASS=81 FAIL=0`: round 7's 79 and the trace-check and observer controls).
  At `c12cf7f59` the planted full-import control wrote its expected check failure to the gate's
  records (above); at `10667c504` the run's 218 records hold no check record. `tests.sh gates`,
  `import_fidelity.sh` (20 ISS-0085 controls), `stage_interfaces.sh` (answer 0), `axioms.sh`
  (29 passed) and the stage end-to-end audit pass at `b25c56ad3` (`import_fidelity.sh` failed at
  `10667c504`: its probe still called `CheckAnswer.run`, and its `name-pinned-twice` control
  expected an exception's text; `b25c56ad3` repairs both). `tests.sh rows` is not rerun at
  `b25c56ad3`, which changes only `import_fidelity.sh` (the gates shard alone runs it) and this
  document;
- `--tool-controls` at `b25c56ad3` for the 17 sites whose classifier or answer channel round 8
  changes (`common:emitter-run`, `common:manifest-validator`, `tests:emitter-full-run`,
  `tests:emitter-planted-run`, `tests:runtime-receipt`, `dual:runtime-receipt`,
  `dual:native-trace-check`, `dual:emitter-run`, `dual:manifest-validator`, `dual:observe` and the
  seven `fidelity:` probe sites): each exits 3 with its `tool-failed` record. The other sites'
  round-7 results are not repeated.

Round 9 ([the check's own verdict](#the-checks-own-verdict-round-9)) changes the runner's rules
(attribution by Lean's ranges, `interrupted`, row forms, signature forms, C2's evidence) and the
harness files `bounded.sh`, `bounded_exec.py`, `slice0_common.sh`, `slice0_dual_route.sh`,
`slice0_native.sh`, `tests.sh` and `dual_route_harness.sh`, adds `declaration_ranges.lean`, and
does **not** re-measure the catalogue: a theorem-build kill whose error lies in a non-theorem
declaration (a `def` a theorem uses) is now `INCOMPLETE`, so the round-8 verdicts above are not
round-9 verdicts until a run measures them (open item). Measured on `x86_64-linux`:

- at `e14497052`: `lake build` (379 jobs), `axioms.sh --update` (goldens unchanged) and
  `axioms.sh` (29 passed), `import_fidelity.sh`, `stage_interfaces.sh` and the stage end-to-end
  audit pass; `tests.sh rows` was `INCOMPLETE` (exit 3): the harness's bound-fault and
  post-bound controls read `sha256sum -c`'s `NAME: FAILED` text, which the new inventory check
  did not print, and its manifest-refusal controls' nested runs exited 1 without a failed check
  (both repaired at `f8843e56b`);
- at `f8843e56b`: `tests.sh rows` passes (83 examples, 135 backend runs,
  `dual_route_harness: PASS=84 FAIL=0`; 295 outcome records, no name recording a step twice, no
  check record), and `readRows` reads its records as a pass (77 rows, none unobserved);
- at `7a7ee1778` (which adds only this document to `f8843e56b`): `--check` passes (the launch
  and ranges controls on real processes, 96 tool sites), `import_fidelity.sh` and
  `stage_interfaces.sh` pass (both source `bounded.sh`), and `--tool-controls` for
  `tests:nested-control`, `tests:dual-route-harness`, `dual:observe` and
  `dual:manifest-validator` each exit 3 with their `tool-failed` record. `lake build`,
  `axioms.sh` and the audit stand from `e14497052`: the later commits change only shell files
  and this document, which none of them reads.

Round 10, on `x86_64-linux`, at `97bad8e1f` (the merge of main into round 10's judge fix
`68c4da33d`): `lake build` (384 jobs), `axioms.sh --update` (goldens unchanged) and `axioms.sh`
(29 passed), `stage_interfaces.sh` and `--check` (102 tool sites) pass; `tests.sh all` passes
(its workspace shard's import fidelity with the LCB `Main` control and the stage-interface
controls, the stage end-to-end audit, 83 examples, 146 backend runs with controls,
`dual_route_harness: PASS=90 FAIL=0`, and the judge controls above); `--tool-controls` for the
six new sites and the six sites now under `tests.sh workspace` each make their entry
`INCOMPLETE`. The catalogue is not re-measured in round 10.

Round 11, on `x86_64-linux`: at the tree of `b67dc0bff` (the merge of #339; the later commits
change only `wrong_compiler.lean`, which no build reads, and documentation), `lake build` (427
jobs), `axioms.sh --update` (goldens unchanged) and `axioms.sh` (29 passed),
`stage_interfaces.sh`, `import_fidelity.sh` and the stage end-to-end audit pass, and the merged
`slice0_bir.lean` and `slice1_driver.lean` elaborate with warnings as errors. At `ec2f9805e`,
`--check` passes (102 tool sites, 41 mutants, 2 controls and the pristine control). At
`27ad33864`, `tests.sh all` passes (83 examples, 146 backend runs with controls,
`dual_route_harness: PASS=94 FAIL=0`, and the round-11 controls above). `--tool-controls` was not
rerun: round 11 adds no tool site. The catalogue is not re-measured in round 11.

Round 12 ([the mutants nothing stopped](#the-mutants-nothing-stopped-round-12)) measures the catalogue again
on `x86_64-linux`. 34 of the 41 mutants have a round-12 verdict and **7 do not** (F5, L2, S1, S2, R2, R3 and
V2); no earlier verdict stands in for them.

- *Two commits.* The run started at `54e641405` (tree `433d99de6`), where the pristine control and both
  controls gave their required verdicts. It stopped there because `declaration_ranges.lean` failed on every
  build with errors in two files. `08f87a612` repairs that helper and its control, and changes nothing else.
  The controls ran again there, with their required verdicts, and so did the mutants not yet measured. The
  final rows of `54e641405` stand: the helper either was not used (the rows kills, V4 and E2) or
  read its files without error. Both runs used two jobs with `LEAN_NUM_THREADS=2`.
- *An interrupted window.* A first start at `08f87a612` was cut by another process on the machine, which
  killed `lake`; the pristine control read `INCOMPLETE` and nothing from it is used.
- *F5 and L2* have no verdict. The theorem build passes and 16 fixture modules fail, but `tests.sh rows` ends
  `INCOMPLETE` before any row: both make the compiler refuse every unchecked program, and the emitter's
  `control-comment-offsets` control throws on that refusal instead of reporting it (`ISSUES.tsv`). At
  `54e641405`, S1 fails the same 16 fixture modules.
- *R2* has no verdict either: its registered rows pass, and the witness pass ends at the refusal of
  `self_add` before it observes `residual_trap`.
- *S1, S2, R3 and V2* were interrupted at `08f87a612` so that the others could finish in the session's time.
- Round 13 measures all seven.
- *Gates.* At `08f87a612`, `tests.sh rows` (the pristine control) and `tests.sh gates` pass.
  `tests.sh verify` passes at `0e799a115`; the two later commits change only the runner and its range helper.

Round 13 ([refusals of a program a control needs](#refusals-of-a-program-a-control-needs-round-13)) measures the
whole catalogue at one commit, `47173760`, on `x86_64-linux`: the pristine control and both controls gave
their required results, all 41 mutants have a final verdict, and none was carried over from another commit.

- *Two runs of that commit.* The first, with two slots, was stopped from outside for memory after seven mutants
  (F1, F5, L2, S1, R2, R3 and V2). `--resume --jobs 1` then kept those seven rows, reran the
  controls and measured the other 34. S2 and F2, cut in the first run, were measured from the start in the second.
- *Verdicts that changed from round 12:* the seven it lacked. The other 34 are the same.
- *The pristine control's rows:* 85 examples, 139 backend runs, `dual_route_harness: PASS=97 FAIL=0`.
- After `47173760`, the first commit changes only documentation, `ISSUES.tsv` and the trust report's text
  (`ConcreteChecks/TrustReport.lean`). The next one merges main with #365, #366 and #367, which change compiler
  sources and add `Concrete.Driver.NoOverRefusal` to the theorem build. The catalogue was not measured again on
  the merge: these verdicts are `47173760`'s, and the closure candidate is measured again.

In round 3's measurement (historical counts: the build and the harness have grown since; round 8's
and round 9's counts are above), the pristine control passed the seal, the theorem build (491
jobs), `lake build` (378 jobs) and `tests.sh rows` (83 examples, 135 backend runs,
`dual_route_harness: PASS=79 FAIL=0`), and all 14 witnesses matched. (Round 2's 87 examples and 143 backend runs counted the witness rows, which
round 3 runs in their own pass.)

## Results

Round 13's verdicts, all measured at `47173760` (tree `44a31bf1`, tool identity `a25e192b…`) on
`x86_64-linux`, with the signature the runner recorded (names shortened). Every theorem named after `build:` is one
whose own source range holds a Lean error:

| id | verdict | what stopped it |
|---|---|---|
| pristine | control ok | - |
| F1-lit-255-as-254 | killed: build | build: `integerDigits_witness` (private), `integerDigits_complete` |
| F2-leading-zero-accepted | killed: build | build: `integerDigits_witness` (private) |
| F3-unreachable-accepted | killed: seal + build | seal: answer 1; build: `body0Work_result` (private), `body_spec` (private) |
| F4-checked-add-wraps | killed: build | build: `lowerWith_consumesEvidence` (private), `mir_simulate_rows` (private) |
| F5-overflow-trap-dropped | REFUSES A VALID PROGRAM; also failing: fixtures, rows | refused by `SSARenaming.ResidualGuard`; fixtures: 16 modules; rows: check failed: manifest controls, BIR oracle controls, comment offsets control, mixed residual sites control, pinned BIR; stopped at the refusal of `source_trap` |
| L1-let-order-swapped | killed: build | build: `lowerBindings_spec` (private), `lowerBindings_prefix` (private), `lowerBindings_boundRoots` (private), `lowerBindings_rootTarget` (private), `mir_simulate_rows` (private) |
| L2-flag-reuses-result-register | REFUSES A VALID PROGRAM; also failing: fixtures, rows | refused by `Interfaces.SSA.WF`; fixtures: 16 modules; rows: check failed: manifest controls, BIR oracle controls, comment offsets control, mixed residual sites control, pinned BIR; stopped at the refusal of `source_trap` |
| L3-return-wrong-binding | killed: build | build: `lowerProgram_promotion` (private), `mir_simulate_rows` (private) |
| L4-discharge-misindexed | killed: build | build: `lowerBindings_spec` (private), `lowerBinding_prefix` (private), `mir_simulate_rows` (private) |
| L5-literal-off-by-one | killed: build | build: `add_safety_eq` (private), `sbm_readAtom` (private) |
| S1-add-operands-swapped | REFUSES A VALID PROGRAM; also failing: fixtures, rows | refused by `SSARenaming.InstRenames.addWithOverflow`; fixtures: 16 modules; rows: check failed: manifest controls, BIR oracle controls, comment offsets control, mixed residual sites control, pinned BIR; stopped at the refusal of `source_trap` |
| S2-op-dropped | REFUSES A VALID PROGRAM; also failing: fixtures, rows | refused by `Interfaces.SSA.WF`; fixtures: 13 modules; rows: check failed: manifest controls, Memory oracle control, BIR oracle controls, mixed residual sites control, pinned BIR; stopped at the refusal of `source_answer` |
| S3-bir-branch-swapped | killed: build | build: `allocateTerminator_restores` (private) |
| S4-bir-instruction-dropped | killed: build | build: `lowerBlockArray_restores` (private), `lowerBlockArray_total` (private), `lowerBlockArrayAux_filter` (private) |
| S5-bir-trap-index-off | killed: build | build: `allocateTerminator_restores` (private) |
| S6-ssa-handoff-check-skipped | killed: build | build: `buildSSAImage_eq_candidate`, `buildSSAImage_result` (private) |
| S7-renaming-check-skipped | killed: build | build: `buildSSAImage_eq_candidate`, `buildSSAImage_result` (private) |
| N1-lcb-trap-word-off | killed: build | build: `sim_terminal` (private) |
| N2-runtime-trap-status-133 | killed: seal + fixtures + rows (witness: miscompiles) | seal: answer 1; fixtures: `qbeDiagnostics_short` (private); rows: `overflow`, `i8_add_ovf`, `u16_mul_ovf`, `i16_sub_ovf`, `u8_sub_ovf` and 8 more differ; check failed: dual-route harness |
| N3-trap-message-changed | killed: build | build: `emitBIRUnvalidated_structural`, `emitBIRUnvalidated_ok_of_wf` |
| N4-lcb-frame-8-short | killed: rows (no witness change) | rows: check failed: dual-route harness |
| N5-runtime-trap-write-dropped | killed: seal + fixtures + rows (witness: miscompiles) | seal: answer 1; fixtures: `qbeDiagnostics_short` (private); rows: `overflow`, `i8_add_ovf`, `u16_mul_ovf`, `i16_sub_ovf`, `u8_sub_ovf` and 8 more differ; check failed: dual-route harness |
| N6-lcb-overflow-bound-off | killed: build | build: `checkedOp_steps` |
| N7-runtime-exit-threshold-255 | killed: seal + fixtures + rows (witness: miscompiles) | seal: answer 1; fixtures: `qbeDiagnostics_short` (private); rows: `boundary`, `w_u16_mul_ok`, `source_boundary` differ |
| V1-llvm-return-sext | killed: rows (witness: miscompiles) | rows: `source_boundary`, `source_exit_200` differ |
| V2-llvm-trap-word-off | killed: rows (witness: miscompiles) | rows: `source_trap`, `source_legal_binder_trap`, `source_two_site_first_trap`, `source_two_site_second_trap`, `source_twelve_site_last_trap` differ; check failed: dual-route harness |
| P1-launcher-gets-component | killed: build | build: `llvmPlan_ok` |
| P2-inventory-digests-inputs | killed: build | build: `inventory_lines` |
| P3-inventory-validation-or | killed: build | build: `validate_inventory`, `validate_safe` |
| P4-replay-comparison-dropped | killed: rows (no witness change) | rows: check failed: replay control |
| E1-link-inputs-premise-dropped | killed: build | build: `lcb_output_linkInputs` |
| E2-cli-unchecked-route-key | not stopped (no witness change) | - |
| C1-planted-survivor | SURVIVOR: miscompiles | - |
| C2-replay-differs | REFUSES A VALID PROGRAM (TOOL-FAILURE); no registered check fails | refused by the replay comparison, as required; the rows stop there too, at `source_lcb_value_limit` |
| V3-llvm-overflow-signed | killed: build | build: the private lemma `intrinsicDeclarations_globals` |
| V4-llvm-edge-split-dropped | not stopped (no witness change) | - |
| V5-llvm-literal-left-refused | killed: build | build: `emitInst_no_global` (private), `emitInst_ok_of_supported` (private) |
| V6-llvm-trap-word-saturates | killed: rows (witness: miscompiles) | rows: `source_twelve_site_last_trap` differ |
| P5-replay-dropped-and-differs | killed: rows (no witness change) | rows: check failed: replay control |
| P6-retained-check-dropped | killed: rows (no witness change) | rows: check failed: replay control |
| R1-ident-digit-refused | killed: build | build: `scanIdentBodyLoop_eq` (since removed), `scanIdentBody_sound`, `scanIdentBody_complete`, `decimal_prefixed_refused` |
| R2-ssa-self-add-refused | REFUSES A VALID PROGRAM; also failing: fixtures | refused by `Memory.HandoffWF`; fixtures: 1 module |
| R3-ssa-budget-cut | REFUSES A VALID PROGRAM (CORE-CHECK, BACKEND-LIMIT); also failing: fixtures, rows | refused by the SSA work budget; fixtures: 1 module; rows: check failed: manifest controls; stopped at the refusal of `source_lcb_value_limit` |

Summary of the 41 mutants in round 13 (the controls C1 and C2 are not counted). Kills by a theorem are kept
apart from kills by tests:

| outcome | count | mutants |
|---|---|---|
| theorem build fails | 22 | F1, F2, F4, L1, L3–L5, S3–S7, N1, N3, N6, V3, V5, E1, R1, P1–P3 (P1–P3 in CLI modules). As before, a kill says a theorem stops building; a falsified statement is shown only for S6, S7, V5 and R1 |
| seal; the theorem build also fails | 1 | F3. Round 3's review found the private `body_spec` fails by proof script only; the private `body0Work_result` was not examined |
| refuses a valid program; stopped by fixtures and rows, no theorem | 5 | F5, L2, S1, S2 (the SSA producer's validator refuses the wrong output, so no wrong program is built); R3 (the work budget refuses) |
| refuses a valid program; stopped by a fixture module only, no theorem | 1 | R2: every registered row passes. Of its witnesses, `self_add` is refused and `residual_trap` gives the pristine result |
| miscompiles; stopped by seal, fixtures and rows, no theorem | 3 | N2, N5, N7 |
| stopped by rows or their checks only, no theorem | 7 | V1, V2, V6 (rows; V2 also the dual-route harness); N4 (frame check); P4, P5, P6 (replay control) |
| not stopped, changes no output and no claim | 2 | V4, E2 |
| **survivors** (every check passes, a witness changes) | 0 | - |

V4 and E2 are not filed as issues, for the [reasons given above](#the-mutants-nothing-stopped-round-12).

**No theorem stops V1, V2 or V6.** Each makes the LLVM backend produce a wrong program, and in slice 0 only tests
stop them: checking LLVM images is slice 1 work
([owner, 2026-12-16](../decisions.md#decided-2026-12-16-llvm-images-slice1)).

**The six that refuse valid programs** are stopped at `47173760` by tests alone. #365 and #367 (R-0759), merged
after that measurement, add theorems about over-refusal; none of them is part of it. With #365's, the theorem
build stops all six ([rerun](#rerun-of-the-refusing-mutants-2026-12-16)).

No mutant is stopped by the proved image checker in this catalogue: the runner builds `x86_64-linux` images
and the checker covers `aarch64-linux`. `source_exit_200` stops V1 together with `source_boundary`;
`source_twelve_site_last_trap` is the only registered row that stops V6, and it also fails under N2 and N5.

The table below describes each mutant and what rounds 3 and 8 measured, unchanged between them
(round 8 at `b25c56ad3`). It is history: where it differs from the table above, the table above is current.

"Theorem build fails" means a `theorem` stops building in a module of `theoremTargets`. The
declarations given are the first ones with an error, from the runner's build log. For P1 and P3
that module is one only the CLI imports, not one in the closure of the four headline modules.
"Refuses a valid program" means the compiler refuses, at compile time, a witness the pristine
compiler accepts. No wrong program is emitted, but no theorem rules that out, because the headline
theorems are stated for runs that succeed.

| id | stage | mutation | outcome | evidence |
|---|---|---|---|---|
| C1-planted-survivor | control | LLVM decodes literal 177 as 178 | **SURVIVOR** (required) | every check passes; `lit177`: llvm exit 178, lcb exit 177 (pristine 177 on both) |
| C2-replay-differs | control | the replay run's linked executables get one extra byte | refuses every build (required, with the comparison's message) | `chain`: `TOOL-FAILURE: incomplete (llvm native build differs from its pinned replay)`; registered row `lcb_value_limit [llvm]: build failed`; no other registered check fails |
| F1-lit-255-as-254 | front end | literal 255 scanned as 254 | theorem build fails | `Concrete/Lex.lean` `integerDigits_witness` (private), `integerDigits_complete` (and `decide` examples) |
| F2-leading-zero-accepted | front end | decimal leading-zero refusal dropped | theorem build fails | `Lex.lean` `integerDigits_witness` (private), `integerDigits_complete` |
| F3-unreachable-accepted | front end (sealed) | STMT-14 refusal dropped | **seal**; the theorem build fails by proof script only | seal FAIL. The theorem build fails in the private `body_spec` (`ConcreteSpec/StageInterface.lean:4607` at `553c972e9`; `:1719` when this row was measured, the failing `simp`, which made no progress, at `:1770`), but its statement still holds: the round-3 review repaired only the obsolete proof branch and the unchanged statement checked (not repeated in round 4). No theorem statement stops F3 |
| F4-checked-add-wraps | lowering | every add marked statically discharged | theorem build fails | `Concrete/Core/LowerMIR.lean` `lowerWith_consumesEvidence` (private), `mir_simulate_rows` (private) |
| F5-overflow-trap-dropped | SSA | overflow guard branches to the continuation on both arms | **refuses a valid program**; fixtures fail | theorem build passes; 9 fixture modules fail (e.g. `ConcreteChecks/StageInterfaces/Memory/EntryReentry.lean:44` `register_entry_reentry`, `Concrete.Certificate`); rows not run; `residual_trap`: `stage validation failed: Concrete.Memory.SSARenaming.ResidualGuard` |
| L1-let-order-swapped | lowering | a binding's instructions placed after the rest of the block | theorem build fails | `LowerMIR.lean` `lowerBindings_spec` (private), `lowerBindings_prefix` (private) |
| L2-flag-reuses-result-register | SSA | overflow flag gets the result's register | **refuses a valid program**; fixtures fail | theorem build passes; 9 fixture modules fail; rows not run; `residual_trap`, `residual_fits`: `stage validation failed: Concrete.Interfaces.SSA.WF` |
| L3-return-wrong-binding | lowering | `return` reads the previously numbered local | theorem build fails | `LowerMIR.lean` `lowerProgram_promotion` (private), `mir_simulate_rows` (private) |
| L4-discharge-misindexed | lowering | both addition forms of `lowerBinding` look up the next site's discharge (`pos + 1`) | theorem build fails | `LowerMIR.lean` `lowerBindings_spec` (private), `lowerBinding_prefix` (private) |
| L5-literal-off-by-one | lowering | u8 literal encoded one too high | theorem build fails | `LowerMIR.lean` `add_safety_eq` (private) |
| S1-add-operands-swapped | SSA | residual add's operands swapped | **refuses a valid program**; fixtures fail | theorem build passes; 9 fixture modules fail; rows not run; `residual_trap`, `residual_fits`: `stage validation failed: Concrete.Memory.SSARenaming.InstRenames.addWithOverflow` |
| S2-op-dropped | SSA | an ordinary (discharged) add dropped | **refuses a valid program**; fixtures fail | theorem build passes; 5 fixture modules fail; rows not run; `chain`: `INTERNAL: … stage validation failed: Concrete.Interfaces.SSA.WF` |
| S3-bir-branch-swapped | BIR | BIR formation swaps branch arms | theorem build fails | `Concrete/BIR/Build.lean` `allocateTerminator_restores` (private) |
| S4-bir-instruction-dropped | BIR | each block's last instruction dropped | theorem build fails | `BIR/Build.lean` `lowerBlockArray_restores` (private), `lowerBlockArray_total` (private) |
| S5-bir-trap-index-off | BIR | trap names the slot after its table entry | theorem build fails | `BIR/Build.lean` `allocateTerminator_restores` (private) |
| S6-ssa-handoff-check-skipped | evidence | SSA handoff validator not run | theorem build fails | `Concrete/Memory/ReferenceSSAValidation.lean:87`, the private `buildSSAImage_result` (statement needs the validator: `ssa.WF`, through `checkHandoff_iff`); `buildSSAImage_eq_candidate` also fails, by proof shape only (its statement still holds) |
| S7-renaming-check-skipped | evidence | SSA renaming validator not run | theorem build fails | `ReferenceSSAValidation.lean:92`, the private `buildSSAImage_result` (statement needs `Nonempty (CheckedRenaming …)`); `buildSSAImage_eq_candidate` fails by proof shape only |
| N1-lcb-trap-word-off | LCB | LCB body returns the next slot's trap word | theorem build fails | `Concrete/Backend/ValidateEmit.lean` `sim_terminal` (private) |
| N2-runtime-trap-status-133 | runtime (sealed) | LCB runtime exits 133 instead of 134 on a trap | seal + fixtures + rows; no theorem | theorem build passes; seal FAIL; `ConcreteChecks/StageInterfaces/BoundaryCleanup.lean:89` `qbeDiagnostics_short` (private); 13 LCB rows fail, e.g. `FAIL overflow [lcb]: status 133 (expected 134)` |
| N3-trap-message-changed | LCB | emitted trap line says `overfluw` | theorem build fails | `Concrete/Backend/EmitLCB.lean` `emitBIRUnvalidated_structural`, `emitBIRUnvalidated_ok_of_wf` |
| N4-lcb-frame-8-short | native (LCB dependency) | AMD64 prologue reserves 8 bytes less than the frame | **not stopped**, no witness change | everything passes; see weak spot 3 |
| N5-runtime-trap-write-dropped | runtime (sealed) | LCB runtime exits 134 without writing the trap line | seal + fixtures + rows; no theorem | theorem build passes; seal FAIL; `BoundaryCleanup.lean:89`; 13 LCB trap rows fail with empty stderr |
| N6-lcb-overflow-bound-off | LCB | adapter's overflow compare against `2^bits + 1` | theorem build fails | `Concrete/Backend/LCBWordLemmas.lean` `checkedOp_steps` |
| N7-runtime-exit-threshold-255 | runtime (sealed) | LCB runtime treats 255 as a trap word | seal + fixtures + rows; no theorem | theorem build passes; seal FAIL; `BoundaryCleanup.lean:89`; `FAIL boundary [lcb]: status 134 (expected 255)` and 2 more |
| V1-llvm-return-sext | LLVM | component sign-extends a u8 return word | rows only; no theorem | `FAIL source_boundary [llvm]: status 134 (expected 255)`; `lit255`: llvm exit 134 |
| V2-llvm-trap-word-off | LLVM | component returns `257 + slot` on a trap | rows only; no theorem | `source_trap [llvm]` and 4 more LLVM rows print the runtime's error line instead of the trap line |
| V3-llvm-overflow-signed | LLVM | an unsigned residual add calls the signed overflow intrinsic | theorem build fails | `Concrete/Backend/EmitLLVM.lean`, the private lemma `intrinsicDeclarations_globals` |
| V4-llvm-edge-split-dropped | LLVM | a branch to one parameterized block on both arms is not split | **not stopped**, no witness change | no slice 0 program has the shape (the overflow guard's arms go to different blocks) |
| V5-llvm-literal-left-refused | LLVM | LLVM refuses an operation whose left operand is a literal | theorem build fails, at a statement | `Concrete/Backend/EmitLLVM.lean:1246` in the private `emitInst_ok_of_supported` (`:1111`), whose conclusion `∃ items, emitInst language op = .ok items` for every supported reachable operation V5 falsifies (it refuses the operation; `firstUnsupported` is unchanged); a lemma of `emitBIR_ok_of_wf`. The private `emitInst_no_global` (`:580`) also errs (`:637`–`:644`), by proof script only: it constrains successful emissions, which an added refusal leaves as they are |
| V6-llvm-trap-word-saturates | LLVM | LLVM trap word saturates at slot 1 | **SURVIVOR: miscompiles** | every check passes; witness row `trap_slot2` on LLVM prints the trap line of site 1 instead of site 2; LCB is right |
| P1-launcher-gets-component | publication | LLVM plan writes the component as `launcher.ll` | theorem build fails (CLI module) | `Concrete/Native/Plan.lean` `llvmPlan_ok` |
| P2-inventory-digests-inputs | publication | `Trace.inventory` alone hashes each job's inputs under its output names | theorem build fails (measured 2026-12-16 at `f6b1cea72`; rounds 3 to 9: rows only, two checks) | `Concrete/Native/Runner.lean:179`, in `Trace.inventory_lines` (R-0754); its rows no longer run. Before that theorem: the CLI publishes the wrong inventory; the dual-route harness fails it twice, independently: `sha256sum -c` (round 9: `bounded_inventory_holds`; `component.o`, `launcher.o`, `llvm.exe: FAILED`, "published inventory or runtime receipt check failed") and `native_trace_check.lean` (`unexpected ordered outputs for LLVM-component-object`, "published native traces failed validation"); `chain` runs correctly |
| P3-inventory-validation-or | publication | inventory validation uses `\|\|` instead of `&&` | theorem build fails (CLI module) | `Concrete/Native/Publication.lean` `validate_inventory` |
| P4-replay-comparison-dropped | publication | native build no longer compared with its pinned replay | **not stopped**, no witness change | everything passes; see C2 and P5 |
| P5-replay-dropped-and-differs | publication | P4 and C2's plant together | **not stopped**, no witness change | with the comparison gone, the replay difference goes unnoticed (the replay's bytes are discarded, so the published executables are right) |
| P6-retained-check-dropped | publication | both calls of the private `verifyRetained` removed | **not stopped**, no witness change | equivalent while no retained file changes during the build |
| E1-link-inputs-premise-dropped | evidence | `P_link_inputs` replaced by `True` in the LCB-path premises | theorem build fails | `Concrete/Chain/NativeLinks.lean` `lcb_output_linkInputs` |
| E2-cli-unchecked-route-key | evidence | `concrete build` selects its claim with the unchecked route key | **not stopped**, equivalent | `checked_overflow` is still refused statically and `chain` is unchanged: the CLI's phases (`Registry.sourcePhaseOf`, `finishOf`) ignore the key's route |
| R1-ident-digit-refused | front end | the production identifier scanner `scanIdentBody` stops an identifier body at a digit (so `u8` splits too) | theorem build fails | `Concrete/Lex.lean:915` `scanIdentBody_sound`, `:927` `scanIdentBody_complete`, `:1531` `decimal_prefixed_refused` |
| R2-ssa-self-add-refused | SSA | SSA producer refuses a residual add of a value to itself | **refuses a valid program**; fixtures fail | theorem build passes; one fixture module fails, `ConcreteChecks/StageInterfaces/Memory/SharedOrigin.lean`, in three theorems: `shared_origin_has_structural_output` (:69), `shared_origin_certificate` (:79) and `one_guard_cannot_cover_two_adds` (:102). Every registered row passes. `self_add`: `stage validation failed: Concrete.Interfaces.Memory.HandoffWF`. That refusal stopped the witness pass before `residual_trap` ran, so `residual_trap` is unobserved |
| R3-ssa-budget-cut | driver | default SSA work budget 64000000 cut to 640000 | **refuses a valid program**; fixtures fail | theorem build passes; `Concrete/Certificate.lean` `raisedManifest_project` and the examples pinning the default; rows not run; `many_adds`: `BACKEND-LIMIT: … attempted tick 640,001 exceeds budgets.ssa-work-ticks = 640,000` (pristine exit 42) |

Summary as of round 8 (history):

| outcome | count | mutants |
|---|---|---|
| theorem build fails | 21 | F1, F2, F4, L1, L3–L5, S3–S7, N1, N3, N6, V3, V5, E1, R1, P1, P3 (P1 and P3 in CLI modules). A statement the mutant falsifies is shown for S6, S7 (the private `buildSSAImage_result`), V5 (the private `emitInst_ok_of_supported`) and R1 (`scanIdentBody_complete`); for the other 17 the runner records the first failing declaration, and whether its statement or only its proof script fails is not separated (open item) |
| seal only; the theorem build fails by proof script only | 1 | F3 |
| refuses a valid program; theorem build passes, fixtures fail | 6 | F5, L2, S1, S2, R2, R3 |
| miscompiles; stopped by seal, fixtures and rows, no theorem | 3 | N2, N5, N7 |
| miscompiles or publishes wrong files; stopped by rows only, no theorem | 3 | V1, V2, P2 |
| not stopped, no witness change | 6 | N4, P4, P5, P6, V4, E2 |
| **survivors** (every check passes, a witness changes) | 1 | V6 |

Changes from round 2. P7 (P2 plus the removal of the private `verifyRetained`) is gone: round 3's P2 patches
`Trace.inventory` alone, which the private `verifyRetained` never reads, so P2 is now the test P7 was. R1 now
changes the scanner the lexer runs (`scanIdentBody`). Round 2 changed `identContinue?`, which only
the lemma `identContinue?_iff` and an example read. R1 still dies in the theorem build, at
`scanIdentBody_sound`/`_complete`, the per-token soundness and completeness theorems.
`Lex.lex_correct` states only soundness of a successful lexing.

Since the charged front end (2026-12-17), the compiler runs `Concrete/LexWork.lean`'s scanner for
`Lex.lexStream` (`lexStream_eq_run`), so F1, F2 and R1 patch both the definition in `Concrete/Lex.lean`,
which the theorems read, and the same site of the loop that runs (`lexWork` in the catalogue); a
patch of the definition alone would change no compiled code. `--check` finds every site once. The rows
above were measured before and are not re-measured. One tool site was added with the front end's
metering controls (`tests:front-end-metering`, which runs `scripts/checks/compiler/front_end_metering.lean`):
`--check` passes with 132.

## Rerun of the refusing mutants (2026-12-16)

The six mutants that refuse valid programs, rerun at commit `595ccc865` on `x86_64-linux`, with the
pristine control (`control ok`). The theorem build now includes `Concrete.Driver.NoOverRefusal`, and it
stops each of them. The round-3 table above is not changed.

| mutant | verdict | stopped by |
|---|---|---|
| F5, L2, S1 | killed: build | the private `Memory.Slice0Shape.lowerInsts_residual_step` (`Concrete/Memory/Slice0SSA.lean`): the segment a residual addition lowers to |
| S2 | killed: build | `Memory.Slice0Shape.lowerInsts_discharged`, the same for a discharged addition |
| R2 | killed: build | the private `lowerInsts_residual_step`: the lowering succeeds on every residual addition |
| R3 | killed: build | `Driver.defaultBudgetIsDecided` (`Concrete/Driver/Registry.lean`) |

A change that makes the SSA renaming check or LCB's body admission refuse a valid program other than
for a resource limit is stopped by a theorem, since both are proved complete on slice 0 up to their limits
(`Driver.NoOverRefusal.RenamingWork.accepts`, `Driver.NoOverRefusal.body_admitted`). So is one that
refuses for a budget the program does not exceed: with LCB's block check lowered to 12 while
still reporting the limit 64, the private `Backend.LCBLimits.validateSource_limit` no longer checks (by hand, in
a scratch copy of the pinned package).

Four more such changes, made by hand one at a time in a scratch copy of commit `1532dd3c0` on
`x86_64-linux`. `lake build Concrete.Driver.NoOverRefusal` passes on the unchanged copy and fails under
each. They are not mutants of the runner, and no row was run under them:

| change | the build fails in |
|---|---|
| the renaming check refuses a residual addition when more than two bindings are live (`checkResidual`) | `passes_checkResidual` (`Concrete/Memory/SSARenamingComplete/Segment.lean`) |
| the matching refuses a function with more than two additions (`matchFunctionAdds`) | `passes_matchFunctionAdds` (`Concrete/Memory/SSARenamingComplete/Adds.lean`) |
| LCB's body admission refuses a block with more than two phis, other than for a limit (`validateSourceWithWork`) | `LCBComplete.validateSource_body` (`Concrete/Backend/LCBComplete/Admit.lean`), and the private `LCBLimits.validateSource_limit`, whose proof follows the function's text |
| the emitter reverses each block's phis (`emitBlock`, `emitBlockFast`) | the older lemma `emitBlock_ok_inv` (`Concrete/Backend/ValidateEmit.lean`), before the completeness proof is reached |

## Coverage of the accepted language

By `Driver.NoOverRefusal.accepted_or_stopped`, the production run accepts every slice-0 program no rule
forbids unless it stops at a named budget. LLVM's code generation, the runtime and the published files are
outside the theorems, so for those the rows are the only check.
`row_coverage.lean` runs every accepted `con:` row through `Driver.uncheckedCore` (the registered
unchecked route's lexer, parser, elaborator, eligibility and typing), decodes the slice-0 program
and matches it against 36 shapes of the accepted language. It refuses (exit 1):

- a manifest line that is not four tab-separated fields;
- a duplicate or empty row id;
- an accepted row whose expectation is not exactly one of the manifest header's forms:
  `exit STATUS STDERR` (status at most 255, stderr `-` or lowercase hex pairs),
  `trap KIND INDEX STDERR` (non-empty stderr) or `llvm exit STATUS lcb resource RESOURCE BOUND MEASURED`;
- an accepted row that the front end refuses.

Spelling (comments, whitespace, grouping, radix and suffix refusals) is left out: per-token
completeness and soundness theorems in `Concrete/Lex.lean` (`identifier_complete`,
`integerLiteral_complete`, …) and the parser's `parseStream_exhaustive` and `parseStream_parity`
cover it. Non-ASCII binder names are not a shape. Slice 0 identifiers are ASCII by specification
(`IdentStart` and `IdentContinue`, `ConcreteSpec/Spec/Surface0.lean`), so no accepted
program has one. Round 2 counted that shape (round-2 review). The `bir:` rows are hand-built
BIR, not source programs, and are not counted.

Round 4 also refuses (exit 1), and does not count, a `con:` row whose slice is not `slice0`, a
`con:` row whose expectation is malformed in any form (`refuse` and `pending-refusal` included;
round 3 dropped them), and an accepted row whose expectation is not what the registered compiler
gives: the Core evaluator must exit with its status; for a trap, LCB's evaluator on the
registered unchecked body must trap at its slot, and the registered trap table's entry at that
slot must have its kind and render its stderr line. Round 3 credited `trap madeUp 999 ff` on
`answer.con` to the slot-2 bucket and dropped a bare `exit`; both are now refused.

Round 5 runs the registered manifest validator (`scripts/checks/lib/test_manifest.py validate`,
which every gate reads the manifest through) first and credits nothing when it refuses the
manifest: it checks trap, refusal and pending-refusal kinds against its tables, the refusal
status, rule, origin and stderr forms, and that a resource measurement exceeds its bound. Round 4
accepted `pending-refusal 999 madeUp`, `refuse 999 madeUp nope bogus bogus` and, crediting six
shapes on `answer.con`, `llvm exit 42 lcb resource bogus 10 0`; all three are now refused. A
refusal row's rule must also be one the rule registry registers (`registeredRules`, read as
`slice0_bir.lean` reads it): `refuse 1 integer_suffix MadeUpRule@1 …`, which the validator's rule
pattern admits, is refused.

Round 6 checks a resource row's claim against the registered compiler as well (the round-5
review credited six shapes to `llvm exit 42 lcb resource bogus 10 11` on `answer.con`, which the
validator admits): the Core evaluator must exit with its status, and the registered checked LCB
route at the profile (`Driver.run`, its failure rendered by `Failure.toRefusal .lcb`) must refuse
with exactly `backendResource "LCB" RESOURCE MEASURED BOUND`, the measurement above the bound, as
`slice0_bir.lean` checks it. An invented label, another bound or another measurement on the
registered row, and an invented label on `answer.con` (which the route accepts), are refused; the
file's `resourceControls` check these five cases when it elaborates. The refusal rows' rule
mapping (`citedRule`) still repeats `slice0_bir.lean`'s, since a script cannot import another
script.

At `e1a1738a7` (the round-4 measure; the manifest is unchanged since `d8592d70b`), again with
the round-5 script at `31ab3e301`'s manifest, and with the round-6 script at this branch's
manifest (unchanged):
30 of 36 shapes were hit by 12 accepted source rows. Round 12 adds two rows, and `--check` now runs the
script (it had stopped elaborating after changes on main). At `08f87a612`:
**32 of 36 shapes are hit by 14 accepted source rows.** Missed:

| shape | what could hide there | witness in the catalogue |
|---|---|---|
| `literal + local` | operand-order bugs in a backend (V5) | `lit_plus_local` |
| `local + itself` | aliasing of the two operands (R2) | `self_add` |
| a named binding never read | dead-code elimination that drops a trapping add | none |
| binder name with a digit | identifier scanning (R1) | `digit_binder` |

The witnesses are the runner's, not registered rows. The two shapes round 12 closes are `exit 128..254`
(`source_exit_200`) and `trap at slot 2 or later` (`source_twelve_site_last_trap`). C1 plants a wrong
value for the literal 177 (on `aarch64-macos` for every constant whose low halfword is 177), which no row uses, so it still survives, as a control must.

## Survivors

- None among the 41 mutants in round 13. V6, the survivor of rounds 3 to 11 (the LLVM component returns
  trap word `256 + min slot 1`), is stopped by the row `source_twelve_site_last_trap`: on LLVM the trap line
  names another site, and LCB is right. The R-0756 enumeration also catches it, at 17 tokens or more. At
  round 13 both were tests: no theorem covered the LLVM trap word. Since #374 the build of the private lemma
  `LLVMDetermines.follow_result` stops under V6, and since round 15 the theorem build includes it (V6 measured
  `killed: build` there in round 15). That is a proof-script stop; whether the public `behaviors_of_bytes`
  excludes V6 is open ([round 16](#c1-on-every-host-and-what-llvmdetermines-states-round-16)).
- C1 is the planted survivor and is reported as one, as required (round 13; round 15 moved its plant, round 16
  plants it on every supported host).

## Weak spots and the roadmap rows that close them

| # | weak spot | mutants | what stops them today | closed by |
|---|---|---|---|---|
| 1 | The LLVM emitter's values (`P_print`). `registered_refines` and `run_refines` cover the LCB backend. `registered_refines_llvm` and `run_refines_llvm` cover LLVM by assuming the printer contract, so a wrong value gets past them. On LLVM, `EmitLLVM`'s structural theorems pin shapes (intrinsic declarations: V3 dies; acceptance of supported operations, the private lemma `emitInst_ok_of_supported` under `emitBIR_ok_of_wf`: V5 dies). Since #374, `Backend.LLVMDetermines.behaviors_of_bytes` states determinacy: two safe, well-formed BIRs, the first within the trap capacity, whose emissions succeed with module pairs of the same bytes have the same behaviors. It states nothing of LLVM's semantics or of a return or trap word. Its private proof relates a BIR's execution to the run of the emitted items on a proof machine (`LLVMMachine`), reading results off the word through the private `Shows` (`word - 256` for a trap): V2 and V6 stop the build in the private lemma `follow_result`, V4 in the private lemma `follow_branch` (round 15), and C1's old plant in the private lemma `decodeLiteral_bits`. Those are proof-script stops; whether the statement excludes each fault is open ([round 16](#c1-on-every-host-and-what-llvmdetermines-states-round-16)). That machine gives every conversion (`trunc`, `sext`, `zext`) one meaning, so the conversion's kind is still `P_print`'s alone: V1 builds. | V1, V2, V6 | at round 13 **no theorem stopped V1, V2 or V6**; only tests did, because checking LLVM images is slice 1 work. V1: the rows `source_boundary` and `source_exit_200`. V2: the five trapping source rows and the dual-route harness. V6: `source_twelve_site_last_trap` (round 12) and the exhaustive enumeration at 17 tokens or more (R-0756, a test run nightly). Since round 15 the build of the private `follow_result` stops V2 and V6 as well. C1 is no longer here: round 15 moved it to weak spot 3 | [R-0754](../../ROADMAP.md#r-0754), in slice 1 ([owner, 2026-12-16](../decisions.md#decided-2026-12-16-llvm-images-slice1)): every LLVM image is checked directly or through an equivalence to the checked LCB image. A defined semantics for the emitted IR subset is [R-0755](../../ROADMAP.md#r-0755). |
| 2 | The LCB runtime's bytes (`Concrete/Backend/Runtime.lean`, sealed; `P_rt`, `P_trap_site`, `P_lcb_runtime_lowering`). The theorem build passes under all three runtime mutants. | N2, N5, N7 | the seal, the `BoundaryCleanup` fixture and LCB rows | [R-0754](../../ROADMAP.md#r-0754): its done-when (3) requires that altered runtime bytes be refused. The premise catalogue (`Concrete/PremiseCatalog.lean`) marks `P_rt` and `P_trap_site` as not needed for an image the checker accepts; [R-0621](../../ROADMAP.md#r-0621) owns the runtime itself. |
| 3 | The AMD64 printer on `x86_64-linux`, under two premises. `P_lcb_compatibility` covers the slice 0 body. `P_lcb_runtime_lowering` covers the runtime, which `lowerRuntime` (`Concrete/Native/Plan.lean`) lowers through the same `AMD64.emitModuleValidated`. The runtime's functions are not leaves: `main` calls `$concrete_body`, `$concrete_rt_write_all`, `$_exit` and `$abort` (`Concrete/Backend/Runtime.lean`), and `concrete_rt_write_all` calls `$write` with values live across the call. In the generated one-trap runtime `main` has a 32-byte frame and `concrete_rt_write_all` a 96-byte one (round-3 review); N4 shortens both by 8 (in the prologue the private `emitFunction` prints, `AMD64.lean`). So every call `main` makes, `$_exit` and `$abort` in libc among them, starts with `%rsp ≡ 8 (mod 16)`. `concrete_rt_write_all`, entered from `main` with the opposite parity, shortens its own frame by 8 as well, which restores the alignment, so its call to `$write` is aligned on that path. In each shortened function the return address a call pushes lands in that function's lowest frame slot. That every row's run passes shows only that this libc and today's slot use tolerate it, not that no slice 0 program can observe it. | N4, C1 | for N4 the frame check of the published x86-64 assembly (round 12, a test on the assembly text); for C1, a wrong constant planted there since round 15, nothing (a control; on the arm64 hosts round 16 plants it in the AArch64 printer and in the verified path's text, [round 16](#c1-on-every-host-and-what-llvmdetermines-states-round-16)) | A checker of the linked `x86_64-linux` image. [R-0754](../../ROADMAP.md#r-0754)'s covers `aarch64-linux` only, where N4 changes nothing ([round 12](#the-mutants-nothing-stopped-round-12)). |
| 4 | The replay comparison (`Concrete.Native.buildSelection`, listed under `P_build_orchestration`; replay by digest under `P_digest_binding`; both in `Concrete/PremiseCatalog.lean`). Only the replay control sees the comparison go: the published bytes do not change. | P4, P5, C2 | C2 shows the comparison is live; the replay control fails when it is gone (round 12, a test) | [7d.4](../decisions.md#step-7d-implementation-and-whole-path-gate): the pinned-rebuild replay through the same Lean runner, and an offline replay checker with a soundness theorem. |
| 5 | The published sha256 inventory (`Concrete.Native.Trace.inventory`, listed under `P_digest_binding`). `Trace.inventory_lines` proves that the inventory lists every file of the run that SHA-256 accepts with its digest (it stops P2), not that it lists nothing else. | P2, P6 | for P2 the theorem; for P6 the replay control (round 12, a test); also two dual-route harness checks on the CLI's published files: the inventory's digests recomputed (`bounded_inventory_holds`; `sha256sum -c` until round 9) and `native_trace_check.lean`'s comparison of trace output digests with the inventory | [7d.4](../decisions.md#step-7d-implementation-and-whole-path-gate): the Lean SHA-256 and canonical framing with a registered typed image claim, field-coverage checks and transactional receipt writing. |
| 6 | Acceptance. The headline theorems hold for runs that succeed, so a mutant that refuses valid programs is stopped by a theorem only where a stage has its own completeness theorem: the lexer (`scanIdentBody_complete`: R1), the LLVM emitter (the private `emitInst_ok_of_supported` under `emitBIR_ok_of_wf`: V5), the validators (`checkHandoff_iff`) and, on slice 0, the production run `Driver.run`, not the native steps of `concrete build` after it (`Driver.NoOverRefusal.accepted_or_stopped`: a program no rule forbids is accepted or stops at a named budget). | F5, L2, S1, S2, R2, R3 | at round 13's commit, no theorem: the producer's own validator refuses the program (for R3, the work budget does), the fixtures fail, and for all but R2 the rows fail too. R-0759's theorems, merged after that measurement, stop all six in the theorem build ([rerun](#rerun-of-the-refusing-mutants-2026-12-16)) | [R-0759](../../ROADMAP.md#r-0759) (its no-over-refusal clause, `Driver.NoOverRefusal.accepted_or_stopped` and `no_internal_failure`, and its decided budget rule, `Driver.defaultBudgetIsDecided`; all proved since). |
| 7 | Closed in round 13. Through round 9 `tests.sh rows` built the `Concrete.Certificate` fixtures first, so a fixture failure hid the rows; since #340 (round 10) it builds only LCB's command line and the emitter's import closure. Measured in round 13: with fixtures failing under all six mutants, the rows run and end with a verdict. | F5, L2, S1, S2, R2, R3 | fixtures and, for all but R2, the rows | - |

V4 and E2 change nothing a slice-0 build produces; the argument is in
[round 12](#the-mutants-nothing-stopped-round-12). P6 removes a check that a build with the pinned tools never
triggers; its control makes it trigger.

## Missing theorems for the mutants no theorem stops

Each mutant stopped only by tests, fixtures or the seal would be stopped by one of
the statements below. The first two rows' have since been proved in a theorem target. P2's is in
[`WrongCompilerGaps.lean`](../../ConcreteChecks/WrongCompilerGaps.lean) as a
`def … : Prop` giving the exact statement, not proved. That file also holds `budgetCut_not_decided`, the
control of R3's theorem, the first row's statement for the sources `concrete build` loads, as an
instance of its theorem, and `cliRouteKey_inert`, which is about E2 and no missing theorem. The image checker's is
an obligation in text, handed to the image-checker stream (round 6).

| mutants | missing theorem | roadmap row |
|---|---|---|
| F5, L2, S1, S2, R2 | none now: `Driver.NoOverRefusal.no_internal_failure` states that no production run on a slice-0 source, on any profile and route, fails with a failure the CLI reports as `INTERNAL` (exit 4). The theorems it rests on stop these five mutants ([rerun](#rerun-of-the-refusing-mutants-2026-12-16)) | [R-0759](../../ROADMAP.md#r-0759) |
| R3 | none now: `Driver.defaultBudgetIsDecided` (`Concrete/Driver/Registry.lean`, in the trust report) states `Driver.ssaWorkOf settings = settings.ssaWorkTicks.getD Manifest.ssaWorkTicksDefault`, where the specification's `ssaWorkTicksDefault = 64000000` is written from the [2026-12-06 decision](../decisions.md#decided-2026-12-06-ssa-work-ticks), not from the compiler's constant. The statement is false for R3's function (`budgetCut_not_decided`). The theorem stops the mutant ([rerun](#rerun-of-the-refusing-mutants-2026-12-16)) | [R-0759](../../ROADMAP.md#r-0759) |
| N2, N5, N7, V1, V2, V6, N4 | the image checker's soundness, with production evidence and OS coverage; not stated in this branch (round 6), see [the obligation handed to the image-checker stream](#obligation-handed-to-the-image-checker-stream-r-0754). V2 and V6: since #374 the build stops in the private lemma `LLVMDetermines.follow_result` (round 15); whether the public `behaviors_of_bytes` (determinacy) excludes them is open ([round 16](#c1-on-every-host-and-what-llvmdetermines-states-round-16)) | [R-0754](../../ROADMAP.md#r-0754) (V1, V2 and V6, on LLVM, in slice 1) |
| V4 | a statement that the emitted branch passes each arm's block arguments; since #374 the build stops in the private lemma `LLVMDetermines.follow_branch` (round 15), and whether `behaviors_of_bytes` excludes V4 is open ([round 16](#c1-on-every-host-and-what-llvmdetermines-states-round-16)). No slice 0 program has V4's shape ([the argument](#the-mutants-nothing-stopped-round-12)) | slice 3 ([open items](#open-items)) |
| P2 | `InventoryDigestsRetainedFiles`: `Trace.inventory plan trace` lists exactly the digests of `trace.files plan`. P2 is now stopped by the weaker `Trace.inventory_lines` (every file's line is listed); the equation is still not a theorem | 7d.4 |

## Obligation handed to the image-checker stream (R-0754)

Rounds 4 and 5 stated the image checker's soundness in `WrongCompilerGaps.lean`
(`ImageCheckerSound`). The round-5 review rejected it twice over: its producer clause checked only
`w.program = p`, which one payload relabelled four times satisfies, and nothing in it connected a
witness's Core and bytes to the registered backend and route; and its readiness came from one
ready environment, where R-0754 requires every modeled operating-system choice. Round 6 removes
the definition and its controls from this branch. The contract belongs to the image-checker
branch (`wip/image-checker-m1`), which owns `ImageClaim` and the checker theorem. The
obligation, for that stream to state and prove in Lean, is:

The owner moved the checking of LLVM images to slice 1 on 2026-12-16
([record](../decisions.md#decided-2026-12-16-llvm-images-slice1)). In slice 0 the obligation covers
LCB images, with the two LCB witnesses of clause 3. Its LLVM half, with the other two witnesses and
the refusal of V1, V2 and V6, is owed in slice 1. Until then the image
checker does not stop those three.

For each target R-0754 checks, and each image claim (`conditionalStack`, `provedStack`):

1. **Soundness.** For every profile on the target and every native model that follows the
   verifier's registered execution policy, an image the checker accepts satisfies the claim's
   exact proposition `ImageClaim.proposition`: it decodes, it has a readiness witness, it is
   `ImageCorrect` and, for `provedStack`, `ImageStackAdequate`. The reference, the execution
   policy and the witness images are the verifier-owned registry's entry (the target's
   `nativeReference` entry, extended there with no parallel interface), never the checker's
   inputs; the checker is only its decision.
2. **Production evidence.** Each registered witness image is the production output of the
   registered backend and route for its program, as a Lean relation between the witness record
   and the registered producer, not a label the entry asserts. Its Core is the registered
   producer's for the witness's source and route, named per route: on the checked route the
   admitted Core `Driver.front` produces (`Concrete/Driver/Registry.lean`), on the unchecked
   route the typed Core `Driver.uncheckedCore` produces (same file);
   `Driver.run (production profile) route` (same file) returns the
   backend's output, not a Core. Its bytes are the image the registered native build of that
   backend and route publishes for that Core on the target.
3. **No relabelled payloads.** The witnesses are indexed by backend, route and program, with
   exactly one witness per index, and each witness's payload is the one clause 2 derives for its
   own index, so one Core and image relabelled under several backends or routes does not
   satisfy it. The four producer witnesses of R-0754's done-when (a
   checked-success and an unchecked-trap witness on LCB and on LLVM) are each present and accepted.
   A checker that accepts one registered witness does not stand for the others.
4. **OS coverage.** For each witness image the readiness conditions admit every operating-system
   choice the target's model allows, short writes included (done-when (1)'s non-vacuity of
   readiness): for every such choice there is a launch state and a `RunReady` environment built
   from it, not one ready environment for the whole model.
5. **Negative controls**, each failing only for its clause: an empty registry; an entry missing a
   producer witness; a checker refusing one registered witness; one payload relabelled under two
   indices; a witness whose bytes are not the registered build's output; a policy that admits only
   one operating-system choice.

Under this obligation the checker refuses the images of N2, N5 and N7 (altered runtime bytes),
V1, V2 and V6 (the LLVM component's return and trap words, checked directly or through R-0754's
whole-image equivalence) and N4 (the AMD64 frame), once it covers `x86_64-linux` images: the checker as
landed reads `aarch64-linux` images only. This branch states none of
it in Lean; the coordinator hands it to the image-checker stream.

## Open items

- **The LCB verified path on `aarch64-macos`** (`.lcbVerified`, `lcbPath` in `Concrete/Theorem.lean`)
  is not measured. This host is `Linux x86_64`. On it the LCB body and runtime go through the
  compatibility path (`lcbPath .x86_64Linux = .lcbCompatibility`; `lowerRuntime` uses
  `AMD64.emitModuleValidated`). The rows and witnesses link and run the executables on the host, so
  a mutant in `LeanCompilerBackend.Verified` (the analogue of N4 in its frame layout) or in
  `AArch64.emitModuleValidated` with `macos := true` cannot be observed here. The only arm64 macOS
  hosts this project uses are CI's `macos-15` runners (`.github/workflows/lean_action_ci.yml`).
  Reaching them needs a pushed branch, and writers do not push. The theorem build of such mutants
  is host-independent and could run here, but without the host leg a "not stopped" verdict would
  mean nothing. The leg is open and unqualified: no result in this file covers `.lcbVerified`.
  To close it, add those mutants to the registry and run the runner (which supports `Darwin arm64`
  in `hostTarget`) on a macOS arm64 host.
- Registered rows for the missed shapes: `literal + local`, `local + itself` through an added local, and a dead `let` whose addition traps
  on the unchecked route.
- **ARM hardware.** No row, witness or mutant in this file ran on an ARM machine. Round 12 cross-built
  `aarch64-linux` LCB images here and ran the final-image checker on them; it did not execute them. Every
  native result of this file is `x86_64-linux`'s. C1's arm64 plants (round 16) are read from the code and
  checked as far as this host allows; C1 has run on neither arm64 host.
- A dead-code mutant in the SSA producer for the `named binding never read` shape.
- **The catalogue under the round-7 runner** was not run in rounds 4 to 7; round 8 ran it under
  its own runner at `b25c56ad3` ([Revision measured](#revision-measured)), with round 3's verdicts.
  Closed.
- **The seven mutants without a round-12 verdict** (F5, L2, S1, S2, R2, R3 and V2) have one in
  [round 13](#results). Closed.
- **The closure candidate.** R-0757's done-when asks for the measurement on the exact commit slice 0 closes on.
  [The closing run](#the-closing-run-at-b00910a40-2026-12-20) measured the whole catalogue at `b00910a40` (exit 0, no
  survivor, no valid program refused, both controls as required) and stands for main at `a42ae717f` by the
  reuse account there. Which commit slice 0 closes on is not decided; on any other commit that account is
  redone or the catalogue runs again ([the command](#running-the-whole-catalogue)).
- **V4 in slice 3**, the first slice whose programs can have its branch shape
  ([the argument](#the-mutants-nothing-stopped-round-12)). Since #374 the build of the private lemma
  `LLVMDetermines.follow_branch` stops under V4, for every shape, and since round 15 the theorem build
  includes it: V4 reads `killed: build` (round 15). That is a proof-script stop; whether the public
  `behaviors_of_bytes` excludes V4 is open, as below.
- **Statement or proof script, for the other theorem-build kills.** For each, repair only the
  failing proof under the mutant and check whether the unchanged statement still elaborates, as
  the round-3 review did for F3. Until then those rows say where the build stops, not that a
  statement is false. Since round 15 this includes V2, V4 and V6, whose builds stop in private lemmas of
  `LLVMDetermines` ([round 16](#c1-on-every-host-and-what-llvmdetermines-states-round-16)).
