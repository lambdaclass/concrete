### aarch64-linux image checker: one run for every launch

R-0754 milestone 2, steps 1 to 3 of the
[final-image plan](docs/proposals/final-image-decoder-plan.md#the-general-theorem-for-any-slice-0-aarch64-linux-image).
`Concrete.NativeImage.Arm64Launch` proves, once for all images, that a run whose instructions
touch the stack only through the stack pointer and other memory only in the image's segments runs
the same way under every admissible launch and every choice of the vDSO's bytes, given that the
stack mapping holds the bytes the run uses below the stack pointer (a launch premise the model's
`Admissible` does not imply). `Concrete.NativeImage.Arm64WriteAllSafe` follows the runtime's write
loop over every execution, every outcome of each `write` included, and
`Concrete.NativeImage.Arm64Refine` states the checker's claim (`RunsRefine`) and assembles it from
an every-execution half and a half under the launch premise.

`Concrete.NativeImage.Arm64Check` adds step 4: `check`, run by kernel evaluation on an image's
exact bytes with a per-image certificate (the expected observation, the stack window, the bound,
the reachable instructions with their forms, and how the checked run ends), and `check_sound`:
under all three arm64 profiles the reader accepts the image, and every admissible launch with the
certificate's stack room and every choice of the vDSO's bytes runs as `RunsRefine` states. A
checked image never reaches a UDF word, so never `abort` (`noAbort`). `certify` produces the
certificate; `check` does not trust it.

`ConcreteChecks.NativeImage.CheckWitnesses` runs the checker on the compiler's four committed
aarch64-linux images: each certificate is `certify`'s output, `check` accepts each image, and the
fixture launch gives each an admissible launch and an execution under the launch premise that ends
as expected. `check` refuses the other backend's certificate, another program's certificate, an
image whose `_exit` stub was altered, an image with a `svc #0` planted on its executed path (with a
certificate listing it), and a bound one step short.
