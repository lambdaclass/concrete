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
(`tests/golden/native_image/`): 178 distinct forms on x86_64-linux (172 reachable from the entry),
98 on aarch64-linux (97 reachable). Kernel-checked controls in `ConcreteChecks/NativeImage/` accept
all eight images and refuse one-field corruptions of a real one. No ISA semantics or checker
theorem yet.

Round 2: the reader follows Linux v6.12 `binfmt_elf` where it decides whether an image loads. It
computes `AT_PHDR` as the kernel does (the last `PT_LOAD` holding `e_phoff` in file order) and
proves the table bytes are there (`parse_phdr_bytes`). It bounds `e_phnum` like `load_elf_phdrs`,
limits addresses to `TASK_SIZE` and `vm.mmap_min_addr` (both in the `Profile`, whose
well-formedness is now checked), validates `PT_TLS` and refuses `PT_GNU_PROPERTY` and duplicate
`PT_GNU_STACK`, `PT_PHDR` and `PT_TLS` rows. The census now checks the images the current tree
builds (the host target's by rebuilding them, both Linux targets' in the Nix package check),
follows reachability from the entry, reports each system call's number, and is cross-checked
against `llvm-objdump`. It fixes the x86-64 immediate length under `REX.W` and bare `REX` forms,
and refuses unallocated AArch64 encodings instead of counting them as known.
