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

## Inputs

| File | What it is |
| --- | --- |
| `ans_lcb.s`, `trap_lcb.s` | The `concrete_body` function from the assembly Concrete's package build emits on the LCB backend. Instructions are unchanged. Internal block labels were renamed to `.L` locals, and a NoCompiler signature block was prepended: `#: fn concrete_body`, `#:   out    x0: int`, `#:   stack  32` (`answer`) or `336` (`trap`). |
| `concrete_body.s` | `ans_lcb.s` with a leading comment line; the input of the safety run. |
| `answer_llvm_O0.s`, `answer_llvm_O2.s`, `trap_llvm_O0.s`, `trap_llvm_O2.s` | clang's code for the same program, from Concrete's LLVM output for its `concrete_body` component (`<p>_component.ll`, not archived), with the prepended signature `#: fn concrete_body`, `#:   out    x0: int`, `#:   stack  64`. |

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
| `PageRules`, `linux4K` | `Profile` (`machine`, `pageSize`, `userLimit`), `x86_64Linux`, `aarch64Linux` | `e_machine` joins the profile; one profile per target |
| `Segment`, `endAddress`, `pageStart`, `pageEnd`, `readable`, `writable`, `executable`, `memoryContains`, `pagesContain` | same names | `align` added; `memoryContains` dropped |
| `Segment.fileContainsRange addr 4` (entry check) | `Segment.fileContains addr` | one byte: the fixed 4-byte instruction width is gone; alignment is the ISA's |
| `Segment.supported` and the `p_align` rule of `programHeader` | `Segment.Valid` (decidable structure), `Segment.fault` (diagnostic) | same rules, stated as a proposition the soundness lemmas return |
| `programHeader`, `programHeaders` | `phdrAt`, `rows`, `scan`, `scanOther` | rows decoded first, then checked; typed refusals; `PT_TLS` recorded (at most one), `PT_GNU_PROPERTY` accepted, `PT_GNU_STACK` required exactly once, duplicates refused |
| `sortedLoads` | `firstOverlap` | stricter: no two loads share a page (NoCompiler allows a shared boundary page for identical file mappings); returns the offending pair |
| `phdrDeclarationOk` | `phdrRowOk` | same field checks, on the recorded row |
| the header checks of `parseElfHeaders` | `checkHeader` | class and data checked separately, `e_ident` version and `e_version` checked, `count * 56 ≤ min page 65536` dropped |
| `parseElfHeaders`, `parseElfWith`, `ElfHeaders` | `parseWith`, `parse`, `Headers`, `Image` | `Except Refusal`; entry, header-table address and `tls` recorded |
| `Elf.segmentAt` (`reverse.find?`), `Elf.byte`, `Elf.readable`/`writable`/`executable` | `Image.segmentAt` (`find?`), `Segment.loadedByte`, `Image.byteAt`, `readableAt`/`writableAt`/`executableAt` | same Linux page rules; mapping order is irrelevant (proved) |
| `parseElfHeaders_congr`, `programHeaders_congr`, `phdrDeclarationOk_congr`, `parseElfWith_congr`, `ElfHeaders.parsedFor` | `parseWith_congr`, `parse_of_prefix`, `parse_ok_of_prefix` | re-proved for the new structure |

New in Concrete, with no NoCompiler counterpart: `parseWith_segments`/`parse_segments` (the
segments are exactly the file's `PT_LOAD` rows in order), `parse_segment_valid`,
`parse_pairwise_disjoint`, `segmentAt_eq_some_iff`, `byteAt_eq_none_iff`, `byteAt_file`,
`byteAt_bss`, `parse_entry`, `entry_executable` and `wxorx`. NoCompiler's `bindCheck_sound` and
`linuxCheck_inMem` (code bytes in the Linux model's memory) are not copied: they are stated over
NoCompiler's ISA-specific memory types, and `byteAt_file` is their ISA-free core here. The
round-2 binding to an ISA model's memory builds on it.

Size: `Elf64.lean` is 734 lines (about 250 adapted from the 295 of `ELF.lean`, the rest new).
These lines count against slice 0's size budget separately from Concrete's own, as R-0754 requires.
