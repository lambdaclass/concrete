### O-IW at the checked image: every admitted launch, provisioned or not

R-0754 milestone 3, part A, round 3 (plan step 4, parts a and b).
`Concrete.NativeImage.Arm64AnyLaunch` relates every admissible launch to a lazy reference state,
with no premise on the launch's stack provisioning (`entry_loose`). The reference state's window
bytes are `lazyFree`, so a reference run that does not fault loads only stack bytes it stored.
`step_loose` shows that every step of a related launch state is a reference step to a related state,
or a store that the launch refuses, stopped at the same program counter.
`Concrete.NativeImage.ReturnCheck.returnsCheck` runs that reference under every arm64 profile to the
first return from `concrete_body` into the call site. When the check accepts an image with the word
`w`, `returnsCheck_sound` shows that every return from the body into the site, in every execution
of every launch Linux admits for the image, returns `w`, with no premise: the returns check also
runs the confinement check of the
[plan](docs/proposals/final-image-decoder-plan.md#part-a-round-3-2026-12-14-step-4-parts-a-and-b)'s
step 4c (see the entry on the body simulation). The check is sound, not a decision procedure: an image whose body loads a stack slot
it never stored is refused (`ReturnCheckControls.unstored_refused`). No premise status changes.
