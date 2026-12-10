# R-0754 round 4 plan: the checker's instruction decoder

Status: plan, written in round 3 (2026-12-09). Nothing here is decided. The first checked target
was then an open owner question ([R-0754](../../ROADMAP.md#r-0754),
[record](../decisions.md#decided-2026-12-09-final-image-checker)), so the plan covers both choices;
the owner chose aarch64-linux, with no libc in checked images, on 2026-12-10
([record](../decisions.md#decided-2026-12-10-libc-target)).
It answers the round-1 review's finding N2: the census decoders accept undefined x86 `0F` opcodes
as forms (`Concrete/NativeImage/Census/X86_64.lean`, the `else some (true, .none)` arm of the
`0F` table), so their "0 undecoded" count describes their tables, not the ISA, and the checker's
decoder must not be derived from them.

## What exists after round 3

- The ELF64 reader (`Concrete/NativeImage/Elf64.lean`) and its load map over any byte source
  (`Headers.byteAt`, `Headers.codeByte`).
- The Linux v6.12 entry state, independent of the ISA (`Concrete/NativeImage/LinuxEntry.lean`):
  the program counter, the stack pointer and the memory map, with the stack's words and strings
  read back and the auxiliary vector tied to the reader's headers. Its admissible launches are
  inhabited for all eight witness images (`ConcreteChecks/NativeImage/EntryControls.lean`).
- The census (`Concrete/NativeImage/Census*.lean`), untrusted tooling: it fixed which encodings
  the images contain (178 distinct x86-64 forms, 172 reachable; 98 aarch64 classes, 97 reachable)
  and is cross-checked against `llvm-objdump`.
- Measured kernel cost of whole-image fetches (`ConcreteChecks/NativeImage/FetchControls.lean`).

## Rules for the decoder, on either target

1. **Written from the architecture's specification, not from the census.** x86-64: the Intel SDM
   volume 2 opcode maps and instruction pages (with the AMD APM where they differ). AArch64: the
   Arm ARM (DDI 0487) encoding index, or the DeepMind model R-0754 allows copying. The decoder
   module will import nothing from `Concrete.NativeImage.Census`, and the census check (a Lean
   program, so no new shell) will fail if the decoder's source names `Census`.
2. **Fails closed.** An encoding outside the decoder's subset, unallocated or reserved, decodes to
   `none`, which the checker refuses. There is no catch-all arm. The subset is chosen from the
   census's data (which forms occur, and which are reachable), but each form's length, operands
   and constraints come from the specification.
3. **Three-way agreement on the real images.** The census check compares, at every reachable
   address, the checker decoder's instruction length and kind with the census's and with
   `llvm-objdump`'s. A disagreement fails the check. The census stays untrusted; this only
   makes its errors and the decoder's visible.
4. **Structured output for the semantics.** The decoder returns an instruction with operands
   (registers, immediates, memory operands with their address computation), the input of the ISA
   semantics. Census form strings are not reused.
5. **Proved properties.** The decoded length is within the ISA's bound (at most 15 bytes on
   x86-64, exactly 4 on AArch64); the decoder reads only the bytes it returns as the instruction
   (a congruence lemma over the byte source); and the bytes come from the loaded image
   (`Elf64.fetch_file`). Fidelity to the hardware stays R-0746's (ISA fidelity), qualified by
   differential tests against `llvm-objdump` and an executable reference.
6. **Kernel cost.** Round 3 measured 0.6 ms per code byte for a kernel replay of a whole-image
   fetch with a per-byte comparison: 0.22 ms of fetch (mostly the segment lookup) and 0.5 ms of
   `UInt8` comparison. A 5296-byte `fetch` exceeds the kernel's recursion limit. The decoder
   therefore reads bytes as `Nat` from a fetch local to the executable segment (`LEBytes`
   division and remainder: about 0.04 ms per byte measured, the walk included), proved equal to
   `Headers.codeByte` once per segment, and the walk over instructions is a flat `List.all` over
   the boundaries the certificate supplies, never a recursion nested once per byte or per
   instruction. Controls are tables decided by one theorem each, not one theorem per case: Lean
   4.35 runs each `decide +kernel` theorem on a thread with a 1 GiB stack reservation, and the 77
   of round 3's reader controls, run at once, exceeded the 64 GiB address-space cap of the CI
   gates (`scripts/checks/lib/limits.sh`; round 4 made them six `List.all` tables).

## If the first target is aarch64-linux

- Decoder: the copied DeepMind AArch64 model's decoder, after the trust-ban review R-0754
  requires (no `native_decide`, `bv_decide`, metaprograms or options), restricted to the 97
  reachable classes and extended to fail closed elsewhere. Fixed width makes the boundaries
  trivial; the work is operand decoding and the unallocated-encoding test.
- Registers at entry: `start_thread` (arch/arm64/include/asm/processor.h:288-306) zeroes every
  general register and sets `pc` and `sp`; `flush_thread` (arch/arm64/kernel/process.c:283-)
  resets the floating-point and SIMD state and `TPIDR_EL0` (`fpsimd_flush_thread`,
  `tls_thread_flush`). These extend `LinuxEntry.EntryState`.
- System calls: `svc #0` with the number in `x8`. The census gives every reachable `svc` a number
  except musl's generic wrapper and one site reached by two paths.
- Already settled by the reader: `PT_GNU_PROPERTY` is refused, so BTI is never enabled; the
  images are linked for 64 KiB pages and accepted under all three page-size profiles.

## If the first target is x86_64-linux

- Decoder: new, from the SDM, for the 172 reachable forms: legacy prefixes, `REX`, the one-byte,
  `0F`, `0F 38` and `0F 3A` maps, `ModRM`/`SIB` with RIP-relative addressing, and immediate widths
  under `66` and `REX.W`. There is no Lean x86-64 model to copy, so the semantics, including flags,
  is also new and is most of the round's work.
- Registers at entry: `elf_common_init` (arch/x86/include/asm/elf.h:156-167) zeroes the general
  registers other than `rax`, which holds `execve`'s return value 0, and the `fs` and `gs`
  bases; `start_thread_common` (arch/x86/kernel/process_64.c:530-) sets `rip`, `rsp`, the
  segment selectors and `rflags`, and the FPU starts in its init state.
- System calls: `syscall` with the number in `rax` and arguments in `rdi`, `rsi`, `rdx`, `r10`,
  `r8`, `r9`; `rcx` and `r11` are overwritten.

## Carried obligations

- The image theorem's launch premise is `LinuxEntry.Admissible`, whose `aboveSegments` field is
  the obligation that the stack lies above every segment. A later theorem that consumes the entry
  state takes it there, not as a separate premise.
- `Admissible` over-approximates the kernel (it does not bound the total size of the strings, the
  stack rlimit or the randomization range). That direction is sound for theorems about every
  admissible launch. The readiness conditions of R-0754 done-when (1) still have to be shown
  inhabited for every operating-system choice the model allows.
- The program break and the vDSO's contents belong to the system-call model.

## Round 5 (2026-12-10): what exists, and what the next round owes

Built in round 5, after the [owner's choice](../decisions.md#decided-2026-12-10-libc-target):

- The six DeepMind Arm64 ISA files, vendored unmodified under `vendor/deepmind-arm64` as the
  `Arm64` library, with `PROVENANCE` (upstream URL, commit, SHA-256 per file), a byte check
  (`scripts/proofs/vendor_bytes.lean`, run by `scripts/proofs/trust_ban.sh`) and a header policy
  for their module-system header (`lean_lex.py scan-vendored`).
- The system-call layer: `Concrete/NativeImage/Syscall.lean` (target-parametric numbers, the
  allowed `write` outcomes, the exit status) and `Concrete/NativeImage/Arm64Svc.lean` (`SvcStep`
  for `svc #0` over the vendored `State`: `write` and `exit_group` only, every other number
  refused; `Step`, the machine step; `Agrees`/`ofEntry` and `fetch_image` linking it to
  `LinuxEntry`). Controls: `ConcreteChecks/NativeImage/SvcControls.lean`.
- The no-libc entry's design: [no-libc-entry.md](no-libc-entry.md).

Owed by the next round:

1. **An owner rule for vendored definitions' equation lemmas.** The import-fidelity gate
   (ISS-0085) lets only a definition's own module export its equation lemmas, and the vendored
   files cannot be edited to realize them. Round 5's proofs therefore unfold vendored definitions
   by `rfl`, `delta` and `exact` up to defeq, never by `simp`, `rw` or `unfold` of a vendored
   name. Before the checker's proofs need those lemmas, the gate needs a companion owner for the
   vendored definers (for example `Concrete.VendoredEquations.<definer>` modules, pinned like the
   sealed definers' `SealedEquations` companions), with a control.
2. **The fidelity premise of `SvcStep`.** That the relation admits every behavior Linux v6.12
   has for `svc #0` on these images is a premise of the process model, recorded in
   `docs/compiler/STAGE_INTERFACES.md`, not a theorem; R-0746 qualifies the vendored ISA model.
3. **The external re-check of the vendored closure.** con-leche and nanoda checked the six files
   in round 5's gate. The image theorem's external replay must cover the vendored constants its
   statement uses, with the rest of its closure.
4. **The entry object and the freestanding link profile** as [designed](no-libc-entry.md), with
   the checker obligations listed there.
