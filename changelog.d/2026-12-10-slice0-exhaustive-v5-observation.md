### Exhaustive harness: every log line records its observation and is judged again; tokens unique per harness process

Logs move to `slice0-exhaustive v5` (`ConcreteChecks/Exhaustive/Harness.lean`). Every case line now
carries a seventh field, the observation it was judged on (`ObservationTrace`). `pass` lines carry
it too. For the build and each image the field records how the process ended, the raw wait status
`/proc` showed of its zombie, and the SHA-256 of its stdout and of its stderr. It also records the
build's stderr bytes in hexadecimal (`err=HEX`), because a refusal is judged by its text. An `INFRA` line,
which has no observation, records `-`. `parseLog` reads only `v5` logs: a log of an earlier version
is refused before its lines are read, by both resume and `summary`, with a message that says why.
Its `pass` lines record no observation, and they were judged by an observer that could take another
child's ending as its own. `parseLog` also refuses a malformed trace:

- a field count other than seven on a `pass` line or nine on any other line;
- an id with a leading zero;
- an exit or signal whose wait status is absent or gives another ending;
- a wait status no process ends with (`Ending.ofWait?`): 65536 or more, a core-dump flag without a
  signal, an exit status beside a signal, a signal above 64, or the stopped and continued forms. The
  same function decodes the live status, so `run` refuses such a status (`INFRA`) and never writes
  it. A core-dump flag beside a signal that dumps no core is still accepted;
- build stderr bytes whose SHA-256 is not the build trace's stderr digest, or no `err=` field;
- a digest that is not 64 lowercase hexadecimal digits;
- images other than none, or `lcb` then `llvm` exactly when the build exited 0;
- a noncanonical form.

No recorded verdict is taken as it stands (Codex review, rev-exhaustive-8: a `pass` line of a
trapping case whose llvm ending was edited to `signaled:6:134` was resumed and counted as a pass).
`judge` now works on the trace a line records. `run` gives each line the verdict `verdictOf`
returns on the trace as the line records it (`Observation.trace` renders the trace and reads it
back). Resume, `summary` and the run's final standing then judge every line of the counted identity
again with the same function (`Log.judged`). A line is refused if its recorded expectation is not
the current answer or its recorded verdict is not the recomputed one. The error names the file,
the line number and the id, so a case passes only if `judge` passes its recorded observation.
Resume now refuses a stale expectation on non-final lines too, not only on final ones. The round-8
form of the trace, without `err=`, is refused as a malformed observation; the header stays `v5`,
since no `v5` log has been merged.

Child tokens come from one counter per harness process (`freshToken`, an `initialize`d reference),
not one per `Spawner`. Two spawners in one process used to give their first children the same token
`child-1`, so a call given the other spawner's child id took that child's exit 134 as its own (Codex
review, rev-exhaustive-7). `watch` also binds every read of one call to the start time (field 22 of
`/proc/PID/stat`) of its first read, so an id taken over by a later process is refused. A refused
call now sends `SIGTERM` to its own child and the child's group. If the child has not ended 10 s
later, the call sends them `SIGKILL`. In either case it reaps the child, so no child is abandoned.
Both signals use the id the runtime holds (`childPid`). Lean 4.35's `Child.kill` is no longer used.
It signals only the group of a `setsid` child, and it sends `SIGKILL`, not the `SIGTERM` its
documentation names: a child that ignored `SIGTERM` ended with status 137 within 1 ms.

New and changed `selftest` controls:

- The misread-id control runs twice, once with one spawner and once with two new spawners, whose
  calls are each their spawner's first. The foreign child stays blocked until the first call's
  lookup has finished.
- `watch` under a running child's binding sees it running. `awaitEnding`, whose `/proc` reads
  after the first show a later start time, refuses the child at its second read.
- A refused child that ignores `SIGTERM` (coreutils `env --ignore-signal=TERM sleep 30`, grace
  period cut to 300 ms) is killed with `SIGKILL` and reaped.
- After the refused calls, no child process of the harness remains: zero zombies and zero children.
- The paired-exit trials and the forced interleaving of the first-`INFRA` control fail explicitly
  when a readiness wait expires.
- A real `pass` line with each of fourteen planted trace faults is refused, and so is the line
  without its trace. The faults include a core-dump flag without a signal (`exited:0:128`), an exit
  status beside a signal (`signaled:6:262`), signal 65, changed build stderr bytes, and no `err=`
  field. Four possible wait statuses (6, 134, 64 and 65280) are read.
- The planted observation faults are judged on their traces. The two that drop an image now have no
  trace, so they are refused rather than judged.
- A trapping case's real `pass` line whose llvm ending is changed to `signaled:6:134` still reads,
  but resume and `summary` both refuse it, naming the line. Unchanged, it is resumed with nothing to
  run and counted as a pass.
- A `v4` log (shard 0's log in round 7's form) is refused by a resumed run and by `summary`.
