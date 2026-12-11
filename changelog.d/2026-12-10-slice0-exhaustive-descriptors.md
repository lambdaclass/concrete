### Exhaustive harness: no descriptor leak per process, and a run stops at its first INFRA verdict

The aarch64 bound-4 run of the `slice0-exhaustive` workflow (CI run 48467509245) failed on all 8
shards with no mismatch. In shard 6, 31,273 cases passed; every later case was `INFRA` with
`too many open files`. The cause was `runProcess` (`ConcreteChecks/Exhaustive/Harness.lean`)
reading each process id with Lean's `IO.Process.Child.pid`. In Lean 4.35 that function declares
the child owned, but its runtime function only reads the field and never releases the child, so
each call leaked the `Child` object and its two piped output handles: two descriptors per process.
The harness now reads the id through `childPid`, which reads the same field from the child's
runtime layout without consuming it, and so depends on the runtime's private object layout.
`selftest` checks it against `Child.pid` on one process, and `runProcess` takes nothing from that
id unless `/proc` shows it under the child's own token
(`changelog.d/2026-12-10-slice0-exhaustive-child-token.md`). Lean fixed
`Child.pid` upstream (leanprover/lean4#15653, in v4.37.0-rc1, not in v4.36.0);
`docs/project/upstream/lean-process-pid-leak.md` records the defect with a minimal reproducer, and
the workaround goes when the toolchain reaches a release with the fix.

`run` now stops at its first `INFRA` line. No worker takes a new case after it (cases already
started finish and are recorded): workers claim cases and write lines under one mutex, and the
line that records the first `INFRA` verdict sets the stop in the same critical section. The run
names that line, the first `INFRA` line it wrote, on standard error and exits 1. The
`INFRA` case and the cases not run are retried by a later run.

Three `selftest` controls go through `runShard`. A run whose only worker cannot write its source
file stops after one case, exits 1, and leaves the shard's other cases not run. Two workers that
both cannot write their source files run five times on a shard of four cases, with the
interleaving forced through `runShard`'s hooks (`Hooks`): each worker's first claim waits until
both have claimed, and the first worker to reach the hook after writing its `INFRA` line waits
there until the other has written its line and tried another claim. That claim must be refused;
each run must write exactly two lines, both `INFRA`, and name its log's first line. Every case at
atoms 3 (32,790 cases, four jobs, an executable that is not a compiler as both builders, so one
process per case) runs under a soft limit of 256 open descriptors (`prlimit`). It runs after every
other fixture has ended with its pipes closed, and before the one that leaves a process holding
them, so its baseline is settled. The control counts `/proc/self/fd` before the run, after each
case's line and after the run. It fails unless every case runs without `INFRA`, the count after the run equals the count before, and the count during
the run stays within four per job plus one of the count before.

One leak remains by design. A process that leaves its session and holds its pipes past the grace
period keeps them, and the thread reading each one, for the rest of the run. That case is `TIMEOUT`.
