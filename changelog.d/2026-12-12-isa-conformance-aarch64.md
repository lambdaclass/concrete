### ISA-model conformance against an aarch64-linux processor (R-0746, round 1)

New catalog premise `P_isa_aarch64` (environment): the vendored DeepMind AArch64 model agrees with
the processor on the slice-0 corpus census's instruction subset (`Arm64Fidelity.inSubset`), on
`X0`–`X30`, `SP`, `PC`, `NZCV` (`Arm64Fidelity.observe`) and the memory the instruction touches. It
is stated at the model (`Concrete/NativeImage/Arm64Fidelity.lean`), never proved, and appears in
the trusted-base golden and the STAGE_INTERFACES table.

`ConcreteChecks/NativeImage/IsaConformance.lean` and `scripts/checks/compiler/isa_conformance.lean`
generate seeded random vectors over that subset as static no-libc aarch64-linux ELF images, run
them and the four corpus images in the model through the checker's own route and on a processor,
and compare registers, flags, `SP`, a memory window, the bytes written and the ending. The local
leg (Tests, gates shard) replays a committed recording made under qemu-user 10.2.1, an emulator;
the new required job `ISA conformance (aarch64-linux hardware)` on `ubuntu-24.04-arm` is the
hardware leg. A planted mutation of `subs`'s carry is caught. Upstream's own tests for the model
were audited and partly rerun (`docs/slice0/isa-conformance.md`).
