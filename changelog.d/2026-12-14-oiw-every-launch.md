### O-IW at the checked image: every admitted launch, provisioned or not

R-0754 milestone 3, part A, round 3 (plan step 4, parts a and b).
`Concrete.NativeImage.Arm64AnyLaunch` relates every admissible launch to a lazy reference state,
with no premise on the launch's stack provisioning (`entry_loose`). The reference state's window
bytes are `lazyFree`, and the step check `looseOk` refuses a load through the stack pointer of a
`lazyFree` byte, so a reference run whose states `looseOk` accepts loads through the stack pointer
only stack bytes it stored. `step_loose` shows that, for related states with `Fits` and a reference
state `looseOk` accepts, every step of the related launch state is a reference step to a related state, or a store that the launch refuses,
stopped at the same program counter.
`Concrete.NativeImage.ReturnCheck.returnsCheck` runs that reference under every arm64 profile to the
first return from `concrete_body` into the call site. When the check accepts an image with the word
`w`, `returnsCheck_sound` shows that every return from the body into the site, in every execution
of every launch Linux admits for the image, returns `w`, with no premise: the returns check also
runs the confinement check of the
[plan](docs/proposals/final-image-decoder-plan.md#part-a-round-3-2026-12-14-step-4-parts-a-and-b)'s
step 4c (see the entry on the body simulation).

The check is sound, not a decision procedure. Its returns run stops, before taking the step
(`looseStop`), at a state that loads a window byte no earlier step of the run stored, whether in the
body or in its caller (a byte still `lazyFree`, which `looseOk` refuses), and the check then refuses
the image (`ReturnCheckControls.unstored_refused`). An
image that discards the loaded value may still have the property and be refused. No premise status
changes.
