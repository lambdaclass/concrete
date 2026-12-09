### Final-image checker in slice 0

Recorded the owner's [2026-12-09 decision](docs/decisions.md#decided-2026-12-09-final-image-checker)
after the bar audit against CakeML, CompCert, seL4 and SPARK. The roadmap schedules R-0754, a
Lean-proved checker of the exact final native image required before slice 0 closes, with the
fitting parts of NoCompiler to be copied under the conditions the row lists, and a planned proof
that each LLVM image is equivalent to the checked LCB image, counted only when it gives the exact
LLVM image every conclusion the LCB image gets (a body-only equivalence does not). R-0754 fills
the image-claim interfaces already in the code and re-points their R-0505 owner references when
it lands. The roadmap adds R-0755 for a later LLVM IR semantics and moves the image work for the
targets slice 0 requires out of R-0505. The first checked target, whether slice 0 waits for later
targets, and slice 0's libc start-up remain open owner questions. The
[research log](docs/project/RESEARCH_LOG.md#2026-12-09-final-image-checker) records the evaluation.
The inputs, result files and commands of its NoCompiler hands-on run are archived in
[docs/project/research/2026-12-09-nocompiler/](docs/project/research/2026-12-09-nocompiler/README.md).
