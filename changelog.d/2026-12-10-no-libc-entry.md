### The no-libc entry, freestanding aarch64-linux images and whole-image runs

R-0754 round 6 implements the no-libc entry with no sealed edit. `Concrete/Native/Entry.lean`
renders the entry object (`_start` and `_exit` calling `exit_group` and `write` calling `write`
by `svc #0`, and `abort`, a UDF word), and the native
policy gains a freestanding aarch64-linux platform that links it with `-nostdlib -e _start`; static
musl stays as the comparison profile. The committed aarch64-linux images are now freestanding, and
the policy qualification on the arm CI job checks each against its musl build (same objects, same
exit code, stdout and stderr). `Concrete/NativeImage/Arm64Run.lean` runs a launched image in the
vendored Arm64 model, and `ConcreteChecks/NativeImage/RunControls.lean` proves, by kernel
evaluation up to the write loop and the symbolic loop lemmas past it, for both backends and the
fixed fixture launch of each image, that executions under the launch premise are bounded, a running
state they reach has a step under it, and every stopped state they reach exited 42 (answer) or
wrote exactly the trap line to stderr and exited 134 (trap), and that one of them stops.
The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
The census checks that every reachable word of a form other than `udf` decodes under the vendored
decoder to an instruction inside the checked domain or to `svc #0`, and that the census's `udf` form and the
UDF space, where the machine's step is `SIGILL`, agree on every swept word. The
import-fidelity gate treats the vendored modules as their own definers (a coordinator default in `docs/decisions.md`).
