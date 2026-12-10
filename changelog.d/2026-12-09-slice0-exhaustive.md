### Exhaustive differential testing of slice 0

Added an exhaustive differential harness for slice 0 (`ConcreteChecks/Exhaustive/`), run as
`lake env lean --run scripts/checks/compiler/slice0_exhaustive.lean`. It enumerates a bounded
slice-0 program space and builds every program on both registered routes: the checked route, with
the real `concrete build`, and the unchecked route, with a builder that takes each backend's
output from the registered unchecked run (`Driver.run (production _) .unchecked`) and publishes it
through the CLI's own native build (`Native.buildInto`). The unchecked builder is compiled as the
executable of a separate Lake project under `.lake/` (the `prepare` subcommand), because the
import-fidelity census refuses a second `main` among the workspace's targets and `lean --run`
would interpret the whole compiler. Both images of every accepted build run.

Each case's expected outcome comes from the specification: the registered slice-0 parser,
`decodeSurface0`, `prepareSurface0`, the route's admission (`Admission.checkInput`, or the static
judgments alone, `CoreInput.checkStatic`, for the unchecked route), and the source execution's
observation `Slice0Source.observe`, which gives the exit status or, for a trap, the status 134 and
the exact stderr bytes. That trap line is rendered by `renderTrapLine` from the sealed interface
`Concrete/Interfaces/Carriers.lean`, inside the source semantics the end-to-end theorem is stated
against; `ConcreteSpec` itself has no slice-0 trap-line rendering yet (spec obligation O4). The
harness compares the build refusal's exit status, rule and byte span, or each image's ending,
stdout and stderr.

The programs come from four families: `+` trees over the boundary literals
`0 1 42 127 128 254 255 256` and the locals `a`, `b`, extra parenthesization, surface defects and
single-token mutations, each source text once (a repeated text keeps its first row in family
order). With the default bound of four leaves there are 286,395 programs, so 572,790 cases. The
expected outcomes below are the specification's predictions (`count`), not observed results: 5,484
programs are predicted to build on the checked route, and on the unchecked route 5,484 to build and
exit and 17,655 to build and trap. The bound of three has 32,790 cases, of which 1,883 are
predicted to trap. The specification answers every case (`count` fails otherwise). No checked case traps, because checked
admission refuses every addition that can overflow (`AdditionFits`). The unchecked route is what
puts the trap comparison into the space.

Every verdict other than `pass` fails `run`, `summary` and the CI shard: a mismatch, a case the
specification cannot answer, a timeout, or a harness failure. A case that has not run yet gives
exit 3, which marks an incomplete run rather than a pass. Timeouts and harness failures are retried
when a run is resumed. Shard logs carry a hash of the enumeration. A resumed run refuses a log from
another enumeration, a malformed or duplicated line, or a recorded answer that differs from the
specification's current answer. `summary` requires every shard of one enumeration and counts
missing ones as not run. A process is killed with its whole group at the deadline. A pipe that
outlives its process cannot hang the harness. A death by signal is read from `/proc` before the
process is reaped, so a SIGABRT crash is never taken for the trap status 134. The controls plant
wrong answers on the expectation side, plant faults in real observations, and check how real
processes end. Each planted fault would go unreported if the harness skipped a backend, ignored
stdout, stderr or the status, read a signal death as an exit, or missed an absent image.

The on-demand workflow `.github/workflows/slice0-exhaustive.yml` runs the shards on concrete-ci-2
or on GitHub's aarch64 Linux runner.

A local run of the bound of three on x86_64 Linux, at commit c49f84505 (before repeated texts were
dropped: 595 more programs on each route), ran all 33,980 cases in
1,895 s with 8 jobs at the lowest priority on a shared machine. Every case passed: 16,990 checked
cases (958 exits, 16,032 refusals) and 16,990 unchecked cases (958 exits, 1,927 traps, 14,105
refusals). There were no mismatches, gaps, timeouts or harness failures.
