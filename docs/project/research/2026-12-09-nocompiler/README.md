# NoCompiler hands-on evidence (2026-12-09)

Inputs and result files from the coordinator's run of NoCompiler on Concrete's slice-0 output,
cited by the [research log](../../RESEARCH_LOG.md#2026-12-09-final-image-checker) and
[R-0754](../../../../ROADMAP.md#r-0754). They are evidence for that entry only; nothing in the
build or the checks reads them.

## Setup

- NoCompiler v0.1.5 at commit `3b788e97279253f0fe925c74255aa281d9b0831c`
  ([upstream](https://github.com/h5i-dev/NoCompiler)), built from source (release
  binaries) with its pinned Lean 4.35.0 toolchain installed through elan.
- Machine: the CI server concrete-ci-2 (Linux). Tools came from `nix shell nixpkgs#elan
  nixpkgs#cargo nixpkgs#rustc nixpkgs#llvmPackages_21.clang-unwrapped nixpkgs#llvmPackages_21.llvm`
  (`llvmPackages_21.clang` for the safety run).
- Programs: slice-0 `answer.con` (returns 42) and `trap.con` (checked overflow trap), built for
  aarch64-linux.
- Concrete side: the LCB assembly and the LLVM IR came from the `fixtures` output of Concrete's
  package build, run in GitHub Actions run
  [48225213596](https://github.com/lambdaclass/concrete/actions/runs/48225213596) (runner
  `ubuntu-24.04-arm`, artifact `aarch64-linux-slice0-fixtures`) at commit
  `71b08ac75ef6c7aca1e96c037e2854f2945cc5d7` on the branch `wip/aarch64-fixture-export`. That
  commit is main at `75c7c3bc5` (#328) plus one exploratory workflow file,
  `.github/workflows/export-aarch64-fixtures.yml`; no compiler source differs from `75c7c3bc5`.
  The workflow's build command was:

  ```
  nix build --no-link --print-out-paths --print-build-logs --max-jobs 1 --cores 4 ".#packages.aarch64-linux.concrete.fixtures"
  ```

  `nix/BuildPackage.lean` runs `emit-policy-fixtures` twice (`first`, `second`) on
  `tests/slice0/answer.con` and `tests/slice0/trap.con`; the inputs below come from
  `first/answer/` and `first/trap/` (`lcb_body.s` and `component.ll`). The two runs' files were
  identical.

## Inputs

| File | What it is |
| --- | --- |
| `ans_lcb.s`, `trap_lcb.s` | The `concrete_body` function from the assembly Concrete's package build emits on the LCB backend. Instructions are unchanged. The `//` comment lines and the `.section .note.GNU-stack` directive were dropped, internal block labels were renamed to `.L` locals, and a NoCompiler signature block was prepended: `#: fn concrete_body`, `#:   out    x0: int`, `#:   stack  32` (`answer`) or `336` (`trap`). |
| `concrete_body.s` | `ans_lcb.s` with a leading comment line; the input of the safety run. |
| `answer_component.ll`, `trap_component.ll` | Concrete's LLVM output for the `concrete_body` component (`component.ll` in the fixture output), unchanged. |
| `answer_llvm_O0.s`, `answer_llvm_O2.s`, `trap_llvm_O0.s`, `trap_llvm_O2.s` | clang's code for the same program, compiled from `<p>_component.ll`, with the prepended signature `#: fn concrete_body`, `#:   out    x0: int`, `#:   stack  64`. |
| `concrete_body42.s` | `concrete_body.s` with the result signature `out x0: int(42)`; the input of the result-42 variant. |

No signature is marked `partial`. These are function bodies, not linked images: no ELF binding,
start-up code, runtime or trap rendering was checked.

## Commands

Run from the NoCompiler checkout with `W` the working directory holding the inputs, each command
prefixed by the `nix shell ... --command` above.

LLVM inputs, for `p` in `answer`, `trap` and `O` in `O0`, `O2`:

```
clang -S --target=aarch64-linux-gnu -$O -o $W/${p}_llvm_$O.raw.s $W/${p}_component.ll
{ printf '#: fn concrete_body\n#:   out    x0: int\n#:   stack  64\n'; cat $W/${p}_llvm_$O.raw.s; } > $W/${p}_llvm_$O.s
```

Equivalence, for `l:m` in `ans:answer`, `trap:trap` and `O` in `O0`, `O2`:

```
nocompiler equiv prove --target aarch64 $W/${l}_lcb.s $W/${m}_llvm_$O.s --kernel-only > $W/eq_${l}_$O.json
```

Typed safety:

```
nocompiler safe check --target aarch64 $W/concrete_body.s
nocompiler safe prove $W/concrete_body.s --kernel-only
nocompiler safe prove --target aarch64 $W/concrete_body.s --kernel-only --export-lean $W/cb.lean
```

The third command also exports the generated Lean proof to `cb.lean`, which was not archived.

Result-42 variant (from the same checkout and shell):

```
nocompiler safe check --target aarch64 $W/concrete_body42.s
nocompiler safe prove $W/concrete_body42.s --kernel-only
```

## Results

Equivalence, from the JSON files (seconds as reported; `typed` is true and `verdict` is `accept`
in all four):

| File | Proof | Mode | `infer_seconds` | `kernel_seconds` | Axioms |
| --- | --- | --- | --- | --- | --- |
| `eq_ans_O0.json` | `total` | `native` | 1.3 | 1.4 | `propext`, `Classical.choice`, `Quot.sound`, `native_decide` axioms for `rel_ok`, `chkL`, `chkR`, `pre_ok`, `outs_ok` |
| `eq_ans_O2.json` | `total` | `native` | 1.3 | 1.4 | same |
| `eq_trap_O0.json` | `total-left` | `native` | 12.4 | 13.4 | same, plus `weaker_ok` |
| `eq_trap_O2.json` | `total-left` | `native` | 10.9 | 12.1 | same, plus `weaker_ok` |

`total` and `total-left` both require both bodies to pass NoCompiler's typed checker with
non-`partial` signatures (`chkL` and `chkR`). `total-left` also proves `sigWeaker` (the right
signature asks no more than the left), so its theorem assumes only the left (LCB) signature's
precondition. All four ran in native mode although `--kernel-only` was passed: v0.1.5 strips the
global flag before parsing, and `equiv prove` takes its mode from its own `--kernel` option.
These equivalences are therefore not kernel-checked.

Typed safety: `safe prove --kernel-only` on `concrete_body.s` proved in 2.1 s with only
`propext`, `Classical.choice` and `Quot.sound`. That run's output was not saved as a file; the
figure is the coordinator's record of it.

Result-42 variant: `concrete_body42.s` was not proved. That run's output was not saved as a file
either; the outcome is the coordinator's record, and which access stopped the proof was not
isolated.

## Copied into Concrete

R-0754 round 1 (branch `wip/image-checker-m1`) copies from NoCompiler commit
`3b788e97279253f0fe925c74255aa281d9b0831c`, Apache-2.0, only
`lean/NoCompiler/Deployment/ELF.lean`, adapted into
[`Concrete/NativeImage/Elf64.lean`](../../../../Concrete/NativeImage/Elf64.lean) with a
modification notice in the file header and in the repository's [NOTICE](../../../../NOTICE).
Nothing was copied from `Image.lean`, `CodeBytes.lean`, `BindLinux.lean`, `Linux/Handoff.lean`
(MIT, Theorem Labs), `lean/LPS/` (LGPL) or the DeepMind AArch64 model.

| NoCompiler (`ELF.lean`) | Concrete (`Elf64.lean`) | Change |
| --- | --- | --- |
| `readBytesLEFrom`, `readBytesLE`, `readBytesLE_eq_of_get`, `readBytesLE_congr` | `readLEFrom`, `readLE`, `readLE_eq_of_get`, `readLE_congr` | renamed; definitions and proofs otherwise as copied |
| `PageRules`, `linux4K`, and the `page.size ∈ {4096, 16384, 65536} ∧ page.userLimit < 2^64` test of `parseElfHeaders` | `Profile` (`machine`, `pageSize`, `minAddress`, `userLimit`), `Profile.WellFormed`, `x86_64Linux`, `aarch64Linux`, `aarch64Linux16k`, `aarch64Linux64k` | `e_machine` and `vm.mmap_min_addr` join the profile; the well-formedness test is kept (round 1 dropped it; restored in round 2), extended with page-aligned bounds and an unmapped first page, and refuses the image (`badProfile`), so `parse_profile` proves it; x86-64's limit is `TASK_SIZE` (`2^47 - 4096`) |
| `Segment`, `endAddress`, `pageStart`, `pageEnd`, `readable`, `writable`, `executable`, `memoryContains`, `pagesContain` | same names | `align` added; `memoryContains` dropped; flag tests use `/` and `%` instead of `testBit` |
| `Segment.fileContainsRange addr 4` (entry check) | `Segment.fileContains addr` | one byte: the fixed 4-byte instruction width is gone; alignment is the ISA's |
| `Segment.supported` and the `p_align` rule of `programHeader` | `Segment.Valid` (decidable structure), `Segment.fault` (diagnostic), `isPow2` | same rules, stated as a proposition the soundness lemmas return; the first-page rule becomes `minAddress ≤ pageStart`; the power-of-two test is `isPow2` instead of `align &&& (align - 1) == 0` |
| `programHeader`, `programHeaders` | `phdrAt`, `rows`, `checkRow`, `scan`, `single?`, `metadataInFile`, `tlsOk` | rows decoded first, then checked; typed refusals; `PT_NOTE` also requires `p_filesz ≤ p_memsz`; `PT_GNU_EH_FRAME` and `PT_GNU_RELRO` accepted in the file; `PT_GNU_STACK` required exactly once and read-write; `PT_PHDR` and `PT_TLS` at most once; `PT_TLS` validated (`tlsOk`); `PT_GNU_PROPERTY` refused (round 1 accepted it unread) |
| `sortedLoads` | `firstOverlap` | stricter: no two loads share a page (NoCompiler allows a shared boundary page for identical file mappings); returns the offending pair |
| the header-table selection of `parseElfHeaders` (the unique load whose file range contains `e_phoff`, then the whole table in it) | `linuxPhdrAddr`, `phdrLoad?`, `headerTableAddress` | the kernel's selection, exactly: the **last** load in file order whose file range contains `e_phoff` (Linux v6.12 `load_elf_binary`), then the whole table in it. NoCompiler refuses two such loads; round 1 instead picked the unique load holding the whole table, which can differ from the kernel's `AT_PHDR` (round-1 review finding B1); round 2 restores the kernel's selector and proves `parse_phdrAddress` |
| `phdrDeclarationOk` | `phdrRowOk` | same field checks, on the recorded row |
| the header checks of `parseElfHeaders` | `checkHeader` | class and data checked as two fields (NoCompiler reads them as one 2-byte field); `e_ident` version and `e_version` checked as in NoCompiler; the `count * 56 ≤ min page.size 65536` bound kept (it is `load_elf_phdrs`'s; round 1 dropped it, restored in round 2) |
| `parseElfHeaders`, `parseElfWith`, `ElfHeaders` | `parseWith`, `parse`, `Headers`, `Image` | `Except Refusal`; entry, `AT_PHDR`, `PT_GNU_STACK`, `PT_PHDR` and `PT_TLS` rows recorded; no fixed entry alignment |
| `Elf.segmentAt` (`reverse.find?`), `Elf.byte`, `Elf.readable`/`writable`/`executable` | `Headers.segmentAt` (`find?`), `Segment.loadedByte`, `Headers.byteAt`, `Headers.executableAt`, and their `Image` forms `Image.segmentAt`, `Image.byteAt`, `readableAt`/`writableAt`/`executableAt` | same Linux page rules; mapping order is irrelevant (proved); since round 3 the load map reads any byte source (`Image.get` for a `ByteArray`, `LEBytes.get` for the kernel-checked fixtures) |
| `parseElfHeaders_congr`, `programHeaders_congr`, `phdrDeclarationOk_congr`, `parseElfWith_congr`, `ElfHeaders.parsedFor` | `parseWith_congr`, `parse_of_get`, `parse_ok_of_get` | re-proved for the new structure |

New in Concrete, with no NoCompiler counterpart: `LEBytes`, `LEBytes.get_ofByteArray`,
`LEBytes.ofChunks` and `LEBytes.size_of_agree` (byte strings as one little-endian number, for cheap
kernel replay of whole images), `parseWith_segments`/`parse_segments`
(the segments are exactly the file's `PT_LOAD` rows in order), `parse_segment_valid`,
`parse_pairwise_disjoint`, `segmentAt_eq_some_iff`, `byteAt_eq_none_iff`, `byteAt_file`,
`byteAt_bss`, `byteAt_bss_page`, `parse_entry`, `entry_executable`, `wxorx`, `parse_profile`,
`parse_pageEnd_lt`, `parse_phnum`, `parse_phdrAddress`, `parse_phdr_bytes`, `parse_stack`,
`parse_phdrRow`, `parse_tls`, `parse_tls_row`, `parse_row_types` (with `checkRow_type` and
`scan_rows`), and the instruction fetch `Headers.codeByte`/`Headers.fetch` (`Image.codeByte`/`Image.fetch`) with
`codeByte_file`, `codeByte_some`, `fetch_file`, `fetch_some` and `entry_fetch`. NoCompiler's
`bindCheck_sound` and `linuxCheck_inMem` (code bytes in the Linux model's memory) are not copied:
they are stated over NoCompiler's ISA-specific memory types, and `fetch_file` is their ISA-free
core here.

Size: `Elf64.lean` is 1383 lines after round 4 (about 250 adapted from the 295 of `ELF.lean`, the rest new).
These lines count against slice 0's size budget separately from Concrete's own, as R-0754 requires.
The Linux entry state (`Concrete/NativeImage/LinuxEntry.lean`, round 3) is Concrete's own, written
from the Linux v6.12 sources it cites; nothing in it comes from NoCompiler (in particular not from
`Linux/Handoff.lean`).
