### Exhaustive harness: no descriptor leak per process, and a run stops at its first INFRA verdict

The aarch64 bound-4 run of the `slice0-exhaustive` workflow (CI run 48467509245) failed on all 8
shards with no mismatch. In shard 6, 31,273 cases passed; every later case was `INFRA` with
`too many open files`. The cause was `runProcess` (`ConcreteChecks/Exhaustive/Harness.lean`)
reading each process id with Lean's `IO.Process.Child.pid`. In Lean 4.35 that function declares
the child owned, but its runtime function only reads the field and never releases the child, so
each call leaked the `Child` object and its two piped output handles: two descriptors per process.
The harness now reads the id through `childPid`, which reads the same field from the child's
runtime layout without consuming it. `selftest` checks it against `Child.pid` on one process, and
`zombieEnding` refuses a process id whose `/proc` entry is not a child of the harness, or a zombie
that does not lead its own session and process group.

`run` now stops at its first `INFRA` line. No worker takes a new case after it (cases already
started finish and are recorded). The run names the line on standard error and exits 1. The
`INFRA` case and the cases not run are retried by a later run.

Two `selftest` controls go through `runShard`. A run whose only worker cannot write its source
file stops after one case, exits 1, and leaves the shard's other cases not run. Every case at
atoms 3 (33,980 cases, four jobs, an executable that is not a compiler as both builders, so one
process per case) runs under a soft limit of 256 open descriptors (`prlimit`). The control counts
`/proc/self/fd` before the run, after each case's line and after the run. It fails unless every
case runs without `INFRA`, the count after the run equals the count before, and the count during
the run stays within four per job plus one of the count before.

One leak remains by design. A process that leaves its session and holds its pipes past the grace
period keeps them, and the thread reading each one, for the rest of the run. That case is `TIMEOUT`.
