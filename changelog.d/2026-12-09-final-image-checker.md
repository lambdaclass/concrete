### Final-image checker in slice 0

Added R-0754: a Lean-proved checker of the exact final native image, required before slice 0
closes, following the owner's decision after the bar audit against CakeML, CompCert, seL4
and SPARK. It copies the fitting parts of NoCompiler (the AArch64 model, ELF reader and
binding proofs, and Linux system-call contract) under attribution, and plans to prove each LLVM image equivalent to the proved LCB image. The
[research log](docs/project/RESEARCH_LOG.md#2026-12-09-final-image-checker) records the evaluation.
