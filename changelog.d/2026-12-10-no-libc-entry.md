### The no-libc entry, freestanding aarch64-linux images and whole-image runs

R-0754 round 6 implements the no-libc entry with no sealed edit. `Concrete/Native/Entry.lean`
renders the entry object (`_start`, `write`, `_exit`, `abort` over `svc #0`), and the native
policy gains a freestanding aarch64-linux platform that links it with `-nostdlib -e _start`; static
musl stays as the comparison profile. The committed aarch64-linux images are now freestanding, and
the policy qualification on the arm CI job checks each against its musl build (same objects, same
exit code, stdout and stderr). `Concrete/NativeImage/Arm64Run.lean` runs a launched image in the
vendored Arm64 model, and `ConcreteChecks/NativeImage/RunControls.lean` proves by kernel
evaluation, for both backends, that every execution under the launch premise of the answer images
exits 42 and of the trap images writes the exact trap line and exits 134.
The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
The census reports that every reachable word decodes under the vendored decoder to an instruction
inside the checked domain, except `udf #0`, where the machine's step is `SIGILL`. The
import-fidelity gate treats the vendored modules as their own definers (a coordinator default in `docs/decisions.md`).
