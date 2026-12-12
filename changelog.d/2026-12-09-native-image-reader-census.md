### Final-image checker, round 1: ELF64 reader and opcode census

R-0754's target-independent groundwork. `Concrete/NativeImage/Elf64.lean` reads static ELF64
little-endian Linux executables into their program headers, `PT_LOAD` segments, entry point and
loaded memory image, and proves that the segments are exactly the file's `PT_LOAD` rows inside the
file, that overlapping segments are refused, that the load map is a function of the address, that
in an accepted image a segment's file-backed bytes are the file's bytes and, with BSS, its bytes
past them read zero to the end of its last page, and that the entry lies in an executable segment. It
is adapted from NoCompiler's ELF reader under Apache-2.0 (new `NOTICE`; the copy is recorded in
[the NoCompiler research note](docs/project/research/2026-12-09-nocompiler/README.md#copied-into-concrete)).
The M1 opcode census (`scripts/checks/compiler/native_image_census.lean`, run by `tests.sh gates`)
lists the encoding forms in the executable segments of the eight committed slice-0 fixture images
(`tests/golden/native_image/`): 178 distinct forms on x86_64-linux (172 reachable from the entry),
98 on aarch64-linux (97 reachable). Kernel-checked controls in `ConcreteChecks/NativeImage/` accept
all eight images and refuse one-field corruptions of a real one. No ISA semantics or checker
theorem yet.

Round 2: the reader's acceptance checks are modelled on the decisions Linux v6.12 `binfmt_elf`
makes about whether an image loads (the reader's acceptance, not a theorem about the kernel's). It
computes `AT_PHDR` by the kernel's rule (the last `PT_LOAD` holding `e_phoff` in file order) and
proves the table bytes are there (`parse_phdr_bytes`). It bounds `e_phnum` like `load_elf_phdrs`,
limits addresses to `TASK_SIZE` and `vm.mmap_min_addr` (both in the `Profile`, whose
well-formedness is now checked), validates `PT_TLS` and refuses `PT_GNU_PROPERTY` and duplicate
`PT_GNU_STACK`, `PT_PHDR` and `PT_TLS` rows. The census now checks the images the current tree
builds (the host target's by rebuilding them, both Linux targets' in the Nix package check),
follows reachability from the entry, reports a candidate number for each system call when its
backward scan recovers one (unknown otherwise), and is cross-checked
against `llvm-objdump`. It fixes the x86-64 immediate length under `REX.W` and bare `REX` forms,
and refuses unallocated AArch64 encodings instead of counting them as known.

Round 3: `Concrete/NativeImage/LinuxEntry.lean` models the Linux v6.12 initial process state of an
accepted image, apart from the ISA's registers: the program counter, the stack pointer and the
memory map with the initial stack (`argc`, argument and environment pointers, the auxiliary vector,
the random bytes, the platform string and the strings), the vDSO left opaque, and the segments as
the reader loads them. A launch holds the launch inputs the model represents (arguments, environment, stack
placement, alignment shift, random bytes, auxiliary values and the vDSO's placement), and an
admissible launch keeps the stack above every segment. Lemmas prove that the auxiliary vector carries the
reader's `AT_PHDR`, `AT_PHNUM`, `AT_ENTRY` and page size, that the memory at `AT_PHDR` holds the
parsed table, that the program counter is the executable entry, and that the stack holds those
words and strings. The load map now reads any byte source, the fixtures hold each image whole as
`LEBytes`, and kernel-checked controls show an admissible launch for all eight images and replay a
whole-image instruction fetch (19 s for the eight; a `ByteArray` literal of one image does not
elaborate without raising `maxRecDepth`). The round-4 decoder plan is
[docs/proposals/final-image-decoder-plan.md](docs/proposals/final-image-decoder-plan.md).

Round 4: fixes for the CI gates. The reader's negative controls are six tables, each decided by
one `List.all` walk (Lean ran each of the 77 `decide +kernel` theorems on a thread with a 1 GiB
stack reservation, past the gates' 64 GiB address-space cap). The census imports only the `Std`
module compiler sources may use, and `RETENTION.tsv` governs `NOTICE`. From the round-2 reviews:
the reader proves that every table row is of an accepted type (`parse_row_types`), that a table
without a recorded `PT_TLS` row has none (`parse_tls_row`) and that the `PT_TLS` image is readable;
every match of a parse lists all constructors, so a parse reaches no well-founded recursion; and
the documented differences from the kernel list every check Linux does not make. The census reads
`xor %ax, %ax`, `ah` operands, `0f 01` register forms (`rdtscp`) and `REX.X` correctly, refuses
truncated instructions and unallocated 32-bit move-wide words, and its `llvm-objdump` cross-check
now covers every census instruction inside the executable sections, refuses reachable ones outside
them, and reads AArch64 aliases as the instructions they stand for.
