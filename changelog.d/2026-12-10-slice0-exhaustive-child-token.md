### Exhaustive harness: each process ending bound to its own child by a per-child token

`runProcess` (`ConcreteChecks/Exhaustive/Harness.lean`) reads how a child ended from
`/proc/PID/stat` (field 52, the raw wait status) while the child is an unreaped zombie, because
Lean 4.35's `Child.wait` reports a death by signal `s` as `128 + s`: an image that writes the trap
line and then dies by SIGABRT would otherwise read as the trap status 134. The process id comes
from `childPid`, which reads the runtime's private layout of the `Child` object. Until now nothing
tied the `/proc` entry it named to this call's child: the registry of claimed ids (`Children`)
refused only an id that another call had already claimed, and the parent check accepted any child
of the harness. If `childPid` had returned another worker's child, the call could have taken that
child's exit 134 as its own, and `Child.wait`'s 134 for its own SIGABRT death would have agreed.

The registry is gone. Each child now runs its program through a symbolic link renamed to a token
`child-N`, fresh for every child of the stage (`Spawner`); the kernel records the last component of
the executed path as the process name (field 2), and a zombie keeps it. `watch` takes an ending
only from a zombie under the call's own token. It accepts a process under the name of the thread
that forked it as not yet executing its program, and refuses any other name. At the deadline it
kills a group only if `/proc` has shown its leader running under the token. A refused call stops
its own child through `Child.kill`, which uses the runtime's own process id. The links live in a
writable subdirectory of the stage (`spawn`), one per program path, made with `ln -s` and renamed
for each child. A child's program now sees that link's path as `argv[0]`.

Limits, stated in `watch` and `runProcess`: a child that renames itself (`prctl (PR_SET_NAME)`, as
coreutils' multicall executable does) or executes another program (as glibc's dynamic loader does
when it is asked to run a static executable) loses its token and is refused, so its case is
`INFRA`. The builders (dynamic Lean executables run by the staged loader) and the images (run
directly) do neither. A process could also set its name to another child's token; nothing the
harness runs does.

New `selftest` controls, all through `runProcess`:

- A stand-in image (`imageSource`, a Lean program run by `lean --run`) writes the trap line to
  stderr and then exits 134: it passes as the trapping program. The same stand-in dying by SIGABRT
  after the same line is a `MISMATCH` (`/proc` reads signal 6; `Child.wait` reads 134).
- Ten times, two calls run at once, one stand-in exiting 134 and one dying by SIGABRT, both
  released by one barrier file once `/proc` shows both running: each call must read its own
  ending.
- A call whose process id is replaced by another running call's child id (`runProcess`'s `watched`
  argument) must refuse it, and the other call must still read its own exit 134.
- A builder that renames itself (coreutils' `true`, run by the staged loader) is refused, not
  judged.
- The build that exits 0 without images is now the `return 0` image that `concrete build` makes,
  run in the loader's place, instead of coreutils' `true`.

The first-`INFRA` control now forces its interleaving through `runShard`'s hooks (`Hooks`, which
replace the `recorded` callback; changelog.d/2026-12-10-slice0-exhaustive-descriptors.md).
`docs/project/upstream/lean-process-pid-leak.md` records the `Child.wait` ambiguity as a second
report draft, with a reproducer, not filed.
