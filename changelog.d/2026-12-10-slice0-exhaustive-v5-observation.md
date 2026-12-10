### Exhaustive harness: every log line records its observation; tokens unique per harness process

Logs move to `slice0-exhaustive v5` (`ConcreteChecks/Exhaustive/Harness.lean`). Every case line now
carries a seventh field, the observation it was judged on (`ObservationTrace`). `pass` lines carry
it too. For the build and each image the field records how the process ended, the raw wait status
`/proc` showed of its zombie, and the SHA-256 of its stdout and of its stderr. An `INFRA` line,
which has no observation, records `-`. `parseLog` reads only `v5` logs: a log of an earlier version
is refused before its lines are read, by both resume and `summary`, with a message that says why.
Its `pass` lines record no observation, and they were judged by an observer that could take another
child's ending as its own. `parseLog` also refuses a malformed trace:

- a field count other than seven on a `pass` line or nine on any other line;
- an id with a leading zero;
- an exit or signal whose wait status is absent, of 16 bits or more, or decodes to another ending;
- a digest that is not 64 lowercase hexadecimal digits;
- images other than none, or `lcb` then `llvm` exactly when the build exited 0;
- a noncanonical form.

The recorded observation is parsed, not judged again: `summary` and resume still count a `pass`
line by its verdict and its recorded expectation.

Child tokens come from one counter per harness process (`freshToken`, an `initialize`d reference),
not one per `Spawner`. Two spawners in one process used to give their first children the same token
`child-1`, so a call given the other spawner's child id took that child's exit 134 as its own (Codex
review, rev-exhaustive-7). `watch` also binds every read of one call to the start time (field 22 of
`/proc/PID/stat`) of its first read, so an id taken over by a later process is refused. A refused
call now reaps its own child after `SIGTERM`; if the child has not ended 10 s later, the error says
it was left running.

New and changed `selftest` controls:

- The misread-id control runs twice, once with one spawner and once with two new spawners, whose
  calls are each their spawner's first. The foreign child stays blocked until the first call's
  lookup has finished.
- `watch` under a running child's binding sees it running, and under a later start time refuses it.
- After the refused calls, no child process of the harness remains: zero zombies and zero children.
- The paired-exit trials and the forced interleaving of the first-`INFRA` control fail explicitly
  when a readiness wait expires.
- A real `pass` line with each of nine planted trace faults is refused, and so is the line without
  its trace.
- A `v4` log (shard 0's log in round 7's form) is refused by a resumed run and by `summary`.
