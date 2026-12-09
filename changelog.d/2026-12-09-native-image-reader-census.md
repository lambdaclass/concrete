### Final-image checker, round 1: ELF64 reader and opcode census

R-0754's target-independent groundwork. `Concrete/NativeImage/Elf64.lean` reads static ELF64
little-endian Linux executables into their program headers, `PT_LOAD` segments, entry point and
loaded memory image, and proves that the segments are exactly the file's `PT_LOAD` rows inside the
file, that overlapping segments are refused, that the load map is a function of the address, that
loaded bytes are the file bytes then zeros, and that the entry lies in an executable segment. It
is adapted from NoCompiler's ELF reader under Apache-2.0 (new `NOTICE`; the copy is recorded in
[the NoCompiler research note](docs/project/research/2026-12-09-nocompiler/README.md#copied-into-concrete)).
The M1 opcode census (`scripts/checks/compiler/native_image_census.lean`, run by `tests.sh gates`)
lists the encoding forms in the executable segments of the eight committed slice-0 fixture images
(`tests/golden/native_image/`): 160 distinct forms on x86_64-linux, 98 on aarch64-linux.
Kernel-checked controls in `ConcreteChecks/NativeImage/` accept all eight images and refuse one-field
corruptions of a real one. No ISA semantics or checker theorem yet.
