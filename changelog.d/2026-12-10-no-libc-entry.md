### The no-libc entry, freestanding aarch64-linux images and whole-image runs

R-0754 round 6 implements the no-libc entry with no sealed edit. `Concrete/Native/Entry.lean`
renders the entry object (`_start`, `write`, `_exit`, `abort` over `svc #0`), and the native
policy gains a freestanding aarch64-linux platform that links it with `-nostdlib -e _start`; static
musl stays as the comparison profile. The committed aarch64-linux images are now freestanding, and
the policy qualification on the arm CI job checks each against its musl build (same objects, same
exit code, stdout and stderr). `Concrete/NativeImage/Arm64Run.lean` runs a launched image in the
vendored Arm64 model, and `ConcreteChecks/NativeImage/RunControls.lean` proves by kernel
evaluation that the answer images exit 42 and the trap images write the exact trap line and exit
134, for both backends. The census reports that every reachable word decodes under the vendored
decoder except `udf #0`. The import-fidelity gate treats the vendored modules as their own
definers (a coordinator default in `docs/decisions.md`).
