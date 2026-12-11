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
