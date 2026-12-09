### Slice 0 meets the CakeML/seL4 bar

Recorded the owner's [2026-12-09 decision](docs/decisions.md#decided-2026-12-09-top-bar) that
slice 0 must meet the CakeML/seL4 standard. Slice 0's closure gains ten conditions. The roadmap
adds R-0756 (exhaustive differential testing up to a size bound), R-0757 (a catalogue of realistic
miscompilations, each stopped by a theorem or a check), R-0758 (an independent second semantics
written from the decision records), R-0759 (refusal soundness and completeness), R-0760
(source-byte theorem roots and parser fuzzing), R-0761 (a from-source toolchain, byte-identical on
two hosts), R-0762 (lean4lean and comparator beside `leanchecker`, con-leche and nanoda, on two
CPU architectures) and R-0763 (a generated one-page trust report and outside expert review).
R-0746 gains a slice-0 hardware conformance increment, and step 7d.4 of R-0743 now requires
`concrete verify` to replay each build in the Lean kernel, so that the claim about a replayed
output does not depend on `P_lean_compiler`. Whether the x86 conformance run waits for the
x86_64-linux target, and who the outside reviewers are, remain open owner questions.
