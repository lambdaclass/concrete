### Exhaustive differential testing of slice 0 (round 1)

Added an exhaustive differential harness for slice 0 (`ConcreteChecks/Exhaustive/`), run as
`lake env lean --run scripts/checks/compiler/slice0_exhaustive.lean`. It enumerates a bounded
slice-0 program space and computes each program's expected outcome from `ConcreteSpec` alone:
the registered slice-0 parser, `decodeSurface0`, `prepareSurface0`, checked admission
(`Admission.checkInput`) and the source interpreter (`Slice0Source.run`). It builds every program
with `concrete build` for both backends, runs both images, and compares the build refusal's rule
and byte span, or each image's exit status, stdout and stderr. The space has four families:
`+` trees over the boundary literals `0 1 42 127 128 254 255 256` and the locals `a`, `b`,
extra parenthesization, surface defects and single-token mutations. With the default bound of four
leaves it has 286,990 programs, 5,507 of them accepted; the bound of three has 16,990. The
specification answers every one of them with an exit status or a located refusal. None of them
traps: slice 0 has no runtime input, and admission refuses every overflowing addition
(`AdditionFits`), so the trap comparison is exercised only by the harness controls. The harness
is shardable and resumable, and its controls check that planted wrong answers are reported as
mismatches. The harness is a library module and not a second `lean_exe`, because the
import-fidelity census (ISS-0085) refuses a second exported `main`.

The on-demand workflow `.github/workflows/slice0-exhaustive.yml` runs the shards on concrete-ci-2
or on GitHub's aarch64 Linux runner.

A first local run on x86_64 Linux checked 10,975 of the 16,990 programs at bound three in
1,156 s, using 4 jobs at 9.5 programs/s. These were all of family A and 665 of family G.
There were no mismatches. Two samples of 170 programs each, covering all four families, also
passed. They ran at 7 to 20 programs/s with 4 jobs on a shared machine whose load average was
about 20. The sample with 18 accepted programs was the slow one, because accepted programs are
built by both backends and run twice.
