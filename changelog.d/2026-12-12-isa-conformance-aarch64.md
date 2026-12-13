### ISA-model conformance against an aarch64-linux processor (R-0746)

New catalog premise `P_isa_aarch64` (environment): the vendored DeepMind AArch64 model agrees with
the processor on the slice-0 corpus census's instruction subset (`Arm64Fidelity.inSubset`, decided
by encoding fields, without the vendored decoder), on
`X0`–`X30`, `SP`, `PC`, `NZCV` (`Arm64Fidelity.observe`) and the memory the instruction touches. It
is stated at the model (`Concrete/NativeImage/Arm64Fidelity.lean`), never proved, and appears in
the trusted-base golden and the STAGE_INTERFACES table.

`ConcreteChecks/NativeImage/IsaGenerator.lean` (whose import closure holds no module of the
vendored model: the import fidelity gate's new `isolated` mode checks it, and the encoding-field
subset's module `Arm64Fidelity.Subset`, from `import_fidelity_isolated.tsv`),
`ConcreteChecks/NativeImage/IsaConformance.lean` and `scripts/checks/compiler/isa_conformance.lean`
generate seeded random vectors over that subset as static no-libc aarch64-linux ELF images, run
them and the four corpus images in the model through the checker's own route and on a processor,
and compare registers, flags, `SP`, a memory window, the bytes written and the ending. The local
leg (Tests, gates shard) replays a committed recording made on an aarch64-linux processor (Arm
Neoverse-N2), in a canonical layout whose vector set must be exactly the declared seeds'; the new
required job `ISA conformance (aarch64-linux hardware)` on `ubuntu-24.04-arm` is the hardware leg
(first run: 6000 vectors, 0 mismatches). A planted mutation of `subs`'s carry and a decoder bug
planted in the model's decoder, refusing a legal logical immediate, are caught; a generator that
filtered through the model's decoder would miss that bug, and the local leg checks both.
`Arm64Run.next` is now `Arm64Run.nextWith Arm64.decode`, the step with its decoder a parameter. Coverage
of the 34 subset forms is counted on the vectors that agree. The vendored decoder refuses architecturally
defined non-canonical logical-immediate rotations; the premise excludes them by name. Upstream's own tests for the model
were audited and partly rerun (`docs/slice0/isa-conformance.md`). The wrong-compiler campaign registers the
local leg's two tool sites (`tests:isa-conformance-exe`, `tests:isa-conformance`).

The slice-0 trust report (`docs/slice0/TRUST_REPORT.txt` and its appendix, regenerated) lists
`P_isa_aarch64` as an environment catalog premise. It is not itself in the list of premises open from
the end theorem to a running LCB image (`Concrete.Premises.composed`). That list names `P_isa`, and
`P_isa_aarch64` is the ISA half of `P_isa` on aarch64-linux, where `nativeReference` registers the
machine (`Arm64ProcessLink.machine`). Its tested-only R-0746 row now
names the three landing jobs that run the hardware and local legs instead of "not on main yet".
