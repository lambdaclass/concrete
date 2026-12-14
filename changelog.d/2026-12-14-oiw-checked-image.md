### O-IW at the checked image: the call site, the table and the reach from the bytes

R-0754 milestone 3, part A, round 2 (plan steps 1 to 3). `Concrete.NativeImage.Arm64Claim.ImageReturnWords`
is stated for an image under the registered aarch64-linux policy, not over the build's handoff.
`Concrete.NativeImage.RuntimeTable.runtimeInput_injective` proves the runtime input's rendering
injective, outside the sealed runtime module. `Concrete.NativeImage.ReturnCheck.returnCheck` checks
an image's bytes against a runtime input. Acceptance implies that the image links the rendered table and
that a run-ready launch under the registered policy returns from its `concrete_body` into its call site
(`returnCheck_sound`); the check is sound, not a decision procedure for those properties. The final-image checker accepts every image `returnCheck` accepts
(`returnCheck_checked`). `imageReturnWords` gives O-IW at such an image for every successful
registered LCB run, given that every return from the body simulates the LCB body (`ReturnsSimulate`),
which the [plan](docs/proposals/final-image-decoder-plan.md#part-a-round-2-2026-12-14-steps-1-to-3-on-the-checked-image)'s
steps 4 and 5 owe. `ConcreteChecks.NativeImage.ImageClaims.reached_of` is removed; the fixture images'
reach comes from the check. No premise status changes.
