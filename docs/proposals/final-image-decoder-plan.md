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
   (a congruence lemma over the byte source); and, for a successful parse, a fetch within a
   file-backed range of an executable segment returns the file's bytes (`Elf64.fetch_file`). Fidelity to the hardware stays R-0746's (ISA fidelity), qualified by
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
- `Admissible` checks the model's layout and value conditions. It allows some choices beyond the
  kernel's limits (it does not bound the total size of the strings, the stack rlimit or the
  randomization range) and restricts launches to the modelled layout (`aboveSegments`). No theorem
  states that every launch Linux produces is admissible: that inclusion, and that the readiness
  conditions of R-0754 done-when (1) are inhabited for every operating-system choice the model
  allows, are still owed.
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
2. **The fidelity premise of `SvcStep`.** That the relation admits every outcome Linux v6.12 has
   for the two modelled calls (`write`, `exit_group`) on these images, apart from the outcomes the
   module headers of `Concrete.NativeImage.Syscall` and `Concrete.NativeImage.Arm64Svc` list as not
   modelled, is a premise of the process model, recorded in
   `docs/compiler/STAGE_INTERFACES.md`, not a theorem; R-0746 qualifies the vendored ISA model.
   The relation's refusal of every other number (`SvcStep.refuse`) is a restriction of the
   checker, not a fidelity claim.
3. **The external re-check of the vendored closure.** con-leche and nanoda checked the six files
   in round 5's gate. The image theorem's external replay must cover the vendored constants its
   statement uses, with the rest of its closure.
4. **The entry object and the freestanding link profile** as [designed](no-libc-entry.md), with
   the checker obligations listed there.

## Round 6 (2026-12-10): what exists, the general theorem, and the re-pin

Built in round 6:

- Item 1 of round 5's list is settled by a
  [coordinator default](../decisions.md#decided-2026-12-10-vendored-import-fidelity): the
  import-fidelity gate counts the six `vendor/deepmind-arm64` modules, read from `PROVENANCE`, as
  their own definers, with controls that a non-vendored definition is still caught and that a
  stale vendored entry is refused. `simp`, `rw` and `unfold` on vendored names are allowed.
- Item 4 is implemented as [designed](no-libc-entry.md): `Concrete/Native/Entry.lean` renders
  the entry object, the policy's freestanding aarch64-linux platform links it with
  `-nostdlib -e _start`, and the committed aarch64 images are freestanding. `QualifyPolicy`
  compares each freestanding build with the musl build on the `ubuntu-24.04-arm` job (identical
  objects, then exit code, stdout and stderr).
- `Concrete/NativeImage/Arm64Run.lean`: a fuelled executor (`runTo`, since round 8; `run` before)
  over the machine step, with a policy at every `write` (`.full`, `.upTo k`, `.failed errno` or
  `.sigpipeAfter k`, each requesting a successor that `svcNext` may refuse), and `runTo_steps` relating it to
  `Arm64Svc.Step`; the launch premise; `ReadyRun`, the executions under it; `AllReady`, the claim
  about every one of them, with its step rules; and `detRun`, a kernel-evaluated deterministic stretch
  (`detRun_sound`). `Concrete/NativeImage/Arm64WriteAll.lean` proves, for both backends and over
  symbolic states (`Concrete/NativeImage/Arm64Sym.lean`), bounded `AllReady` at the runtime's
  write loop from its checked code, frame and buffer conditions and a return continuation, branching
  at each `write` on every positive delivered count. `ConcreteChecks/NativeImage/RunControls.lean`
  proves, by `decide +kernel` up to the loop and by those theorems from there, that each of the four
  committed images parses and launches under its fixed fixture launch (`armLaunch`, vDSO bytes all
  zero) and that executions from the entry state under the launch premise take at most 4000 steps,
  a running state they reach has a step under the premise, every stopped state they reach exited
  with status 42 (answer) or 134 (trap) having written exactly nothing or exactly the trap line to
  stderr, and one such execution stops. Without the
  premise it runs the trap's other outcomes (killed by `SIGPIPE` before the line and after ten of
  its bytes; a write returning `-EPIPE`, and since round 8 `-EAGAIN`, then exit 134 with stderr
  empty), and under it a write returning 7 of its bytes followed by the loop delivering the rest.
  The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
  The write steps `Arm64Run.ShortWrite` and `Arm64Run.FailedWrite` are stated in their documentation.
  The entry of `write_all` is the target of the `bl` that `Arm64WriteAll.callsWriteAll` checks, stated in its documentation.
  `Concrete/NativeImage/EntryWords.lean` checks the entry stubs' words decode to the intended
  instructions.
- The census's vendored-coverage rows (a script check, `vendoredCoverage` in
  `scripts/checks/compiler/native_image_census.lean`): every reached word of a census form other
  than `udf` decodes under `Arm64.decode` to an instruction in the checked Linux domain
  (`Arm64Svc.inDomain`) or to `svc #0`; every `udf`-form word, reached or not, is in the UDF space,
  where the machine's step is `SIGILL`, and no word of another form is.

These are fixture theorems: one launch and one vDSO placement. The checker's theorem quantifies
over both.

### Round 6, item 5: the round-5 review fixes in the model

- **Register widths** (`Syscall.decode`): the number is `x8`'s low 32 bits (Linux's `int`),
  `write`'s descriptor and `exit_group`'s code `x0`'s low 32 bits; buffer and count stay 64-bit.
  Controls: `x8 = 0x100000040` is `write`, `x0 = 0x100000002` writes to stderr
  (`SvcControls.wide_nr_write`, `wide_fd`, `wide_fd_stderr`).
- **The checked Linux instruction domain** (`Arm64Svc.inDomain`): the system-instruction class
  (`Arm64Svc.systemClass`: exception generation, hints, barriers, system-register moves,
  `DC ZVA`, `UDF`) is outside the domain except the allow-list (`Arm64Svc.systemAllowed`: `NOP`
  only). Two members have their own rules: `svc #0` (`Step.svc`) and `UDF`, whose words step to
  `SIGILL` before decoding (`Step.undefined`); `Arm64Svc.decode_udfWord` shows that a word in the
  UDF space is refused by the vendored decoder or decoded as `.udf`.
  Every other member has no step. So a `brk` (which the vendored evaluator turns into `.Exited 101` or
  `.Halted`, where Linux delivers `SIGTRAP`) can never be a normal exit, and `WFI`, `DC ZVA` and
  `MRS Xt, DCZID_EL0`, whose vendored semantics fix what the CPU leaves open, never run; the
  checker must prove that no run reaches one (`RunsRefine`'s safety clause).
  `Arm64Svc.outside_no_step`, `SvcControls.brk1_no_step`, `SvcControls.systemWords_no_step`,
  `RunControls.answer_nop_steps` (on the parsed `answer` LCB image with a `b #4` replaced by `NOP`), `RunControls.brk_patched_refused`
  and the census's domain column.
- **`udf` is `SIGILL`** (`Arm64Svc.Step.undefined`, status `.Signaled 4`), an explicit outcome,
  not a missing successor. `RunControls.udf_patched_executes` (the executor's step on the parsed
  patched image) and `RunControls.udf_patched_sigill` (every stopped state an execution under the
  launch premise reaches has status `SIGILL` and the trap line on stderr).
- **`SIGPIPE`, blocking and `EINTR`**: `SvcStep.sigpipe`; a launch premise
  ([coordinator default](../decisions.md#decided-2026-12-10-stderr-ready-premise));
  `svcStep_total` removed.
  The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
- **The vendored-byte gate** checks the files against the git blobs of the upstream commit that
  the owner decision names, not only against `PROVENANCE`.

### Obligation O-IW: the invalid-word arm is unreachable

The runtime's `main` reaches `invalidLine` and `abort` (now `SIGILL`) exactly when the body's result
word `w` satisfies `w ≥ 256 + n`, `n` the number of lines in the diagnostic table linked into the
image. Nothing proved so far excludes it: `LCBInput.RuntimeMatches`
(`Concrete/Interfaces/Contracts.lean:2946`) fixes the table and the rendered runtime input, not the
word, and holds for any body. The obligation, for each backend and each image built from a
registered output, is an invariant of every reachable return to `main`, in **every** execution of
the machine relation, not only those satisfying a launch premise:

```text
O-IW: for every launch, every state s with Arm64Run.Steps page s₀ s from the entry state s₀,
  and every step of concrete_body's final `ret` into s (s.pc the return address of main's
  `bl concrete_body`), w := s.readReg64 x0 truncated to 32 bits satisfies
  w.toNat < 256 ∨ w.toNat - 256 < diagnostics.length
where diagnostics is
  LCB:  the list RuntimeMatches gives (output.sites mapped by diagnosticLine; mapM keeps the
        length, so diagnostics.length = output.sites.size), rendered by qbeDiagnostics;
  LLVM: the list LauncherMatches gives (bir.sites mapped by diagnosticLine), rendered by
        llvmDiagnostics (launcherItems, Concrete/Interfaces/Contracts.lean:3889).
```

Every execution, because the premise is not needed: if the body makes no `svc` (step 4's
certificate checks it; the runtime's writes are in `main`, after the body returns), every
execution follows the same steps up to the return, and quantifying over `Steps` costs nothing; a
body that writes needs the argument at each of its write's outcomes instead. It is consumed by `check_sound`'s safety
and ends clauses: a run that reaches `abort` ends in `SIGILL`, which no expected observation has.
It is discharged in step 5 below (binding to the source), per backend:

- **LCB, through the registered refinement's target safety.** `registered_refines`
  (`Concrete/Slice0EndToEnd.lean:185`) gives `SourceLCBRefines`
  (`Concrete/Chain/Compose.lean:35`): the source is safe and `BehaviorRefinement` holds, whose
  last clause, given source safety, is `ProgramSafe` of the target, `LCBInput.Execution`
  (`Concrete/Interfaces/Behavior.lean:8`). That execution is `lcbInvocationSemantics`
  (`Concrete/Backend/Observation.lean:20`): a state is safe only if it steps or
  `lcbTerminalFor` projects an observation, and a state at which the body has returned does not
  step. So every reachable return of the LCB body has a projected observation:
  `LCBInput.runtimeResult` (`Concrete/Interfaces/Contracts.lean:2951`) is `some`, which for a
  word `w ≥ 256` needs `output.sites[w - 256]? ≠ none`. With `RuntimeMatches`'s length equation
  this is O-IW at the LCB level for every reachable return, and the body simulation of step 4,
  which relates every image execution of `concrete_body` to an LCB execution, carries it to `w0`
  at every return to `main`.
- **LLVM, by a direct body simulation or exact-image equivalence.** `P_print` relates the
  observations of the opaque LLVM package (a process's exit status and streams), not the body's
  word, so it cannot discharge O-IW. Two routes, either sufficient: a direct simulation of the
  LLVM image's `concrete_body` against the BIR body, whose returned word `bir.sites` indexes as
  `output.sites` does for LCB, with the BIR stage's target safety (from its registered refinement
  and source safety) excluding an unobserved return by the argument of the LCB case; or a proof
  that the LLVM image's body computes, for every input, the word the LCB image's body computes for
  the same source, after which the LCB argument applies. Which one is taken is decided when step 4
  is built; neither is available yet. The equivalence route needs only that equality of the two
  images' `w0` for every input, after which the LCB case applies. The direct route must state, as
  its own obligation, both that every native return has a matching BIR terminal execution and the
  relation between that execution's observation and the native `w0` the emitter encodes, because
  the ABI encoding happens in `Concrete/Backend/EmitLLVM.lean` and no proved stage carries it:

  ```text
  O-IW-LLVM-ABI: for every registered BIR program bir, every launch, and every reachable return of the
    LLVM image's concrete_body into main (a state s with Arm64Run.Steps page s₀ s, entered by
    concrete_body's final `ret`), there is a reachable terminal BIR state σ of bir for the same
    input (a BIR execution of bir from its initial state to σ, σ with no BIR step) such that:
    (a) σ's block ends in `.ret (some ⟨ty, arg⟩)`, ty the u8 integer type and
        arg : SSARead Ty lang.literal ty the typed operand (the one EmitLLVM lowers,
        Concrete/Backend/EmitLLVM.lean:266); the read of arg at σ (the read
        RegView.terminalObservation performs, Concrete/Interfaces/Contracts.lean:3265) yields
        (.scalar (.int .u8 n), afterRead) for some n with IntTy.u8.InRange n, a value and not
        the operand (the form Concrete/Backend/ValidateEmit.lean:3553 derives); BIR's observation at σ
        is `.returned status _` with status = UInt8.ofNat n.toNat; and
        w0.toNat = status.toNat (EmitLLVM's `zext i8 to i32`, Concrete/Backend/EmitLLVM.lean:274-276),
        so w0.toNat < 256; or
    (b) σ's block ends in `.trap slot` with bir.sites[slot.index]? = some entry, BIR's
        observation at σ is the trap of that site, and
        w0.toNat = toBits .u32 (Int.ofNat (256 + slot.index)), a Nat compared with a Nat
        (toBits, ConcreteSpec/Spec/Scalar.lean:128, returns the bit pattern as a Nat; EmitLLVM's
        `.trap slot` terminator, Concrete/Backend/EmitLLVM.lean:282-283), where
        256 + bir.sites.size ≤ 2^32, so toBits .u32 (Int.ofNat (256 + slot.index)) =
        256 + slot.index (no wrap) and w0.toNat - 256 = slot.index < bir.sites.size =
        diagnostics.length.
    Where w0 is x0 at s truncated to 32 bits.
  The other arms of EmitLLVM's return lowering (`.ret none`, a u32, u64, other-width or flag
  value) have no BIR observation from the projection's return arm: at a state that is not
  resource-exhausted, whose PC equals the length of its block's body (a PC past it gives none),
  RegView.terminalObservation reaches the block's terminator and gives none for them. It gives an
  observation before examining the terminator in two cases, `.resourceExhausted` when the state
  is resource-exhausted and an instruction trap when `opTrap` holds at the op under the PC; the
  simulation excludes those (below), and the clause is what excludes the other return arms.
  Consumed by O-IW's LLVM discharge. Where each part comes from: the existence of σ for each
  native return is the body simulation's (step 4, native-to-BIR direction); BIR's target safety
  (ProgramSafe, Concrete/Interfaces/Behavior.lean:8, from the registered BIR refinement and
  source safety) says σ is not stuck, so it has an observation, and does not on its own give σ.
  That the observation is in case (a) or (b), and not the `resourceExhausted` or instruction-trap
  (`opTrap`) arm of RegView.terminalObservation (Concrete/Interfaces/Contracts.lean:3249-3273),
  is part of this obligation, not ProgramSafe's: the simulation excludes the `opTrap` arm from
  EmitLLVM's accepted subset, which refuses residual checks and addresses
  (Concrete/Backend/EmitLLVM.lean:212-214), and a native return is not resource exhaustion.
  The encodings of w0 are EmitLLVM's, carried by the simulation.
  ```

### The general theorem for any slice-0 aarch64-linux image

The checker is a function `check : LEBytes → Certificate → Bool`, run by kernel evaluation on the
exact image bytes, with one soundness theorem, stated over the vendored model:

```text
theorem check_sound (bytes : LEBytes) (cert : Certificate) (ok : check bytes cert = true) :
  ∀ p ∈ arm64Profiles, ∃ h, parseWith p bytes.length (readLEFrom bytes.get) = .ok h ∧
  ∀ l vdso, Admissible .aarch64 p h l →
    RunsRefine p.pageSize cert.bound (ofEntry (entryState .aarch64 p h bytes.get l) vdso)
      cert.observation
```

`arm64Profiles` are `aarch64Linux`, `aarch64Linux16k` and `aarch64Linux64k`
(`Concrete/NativeImage/Elf64.lean:262-268`). `RunsRefine page bound s₀ o` says, for every `Arm64Svc.Step page`-execution from `s₀`:

- **safe**: four separate conjuncts, since having a successor excludes neither a fault nor a UDF
  word.
  (i) *Progress*: every running state an execution reaches has a `Step` successor. By the three
  `Step` rules that says: the fetch succeeds (`Arm64Svc.fetch`), and the fetched word is a UDF
  word (`Step.undefined`, successor status `SIGILL`), or a non-UDF word the vendored decoder reads
  as `svc #0` (`Step.svc`, whose successor may be a refused call), or a non-UDF word it reads as an
  instruction in `Arm64Svc.inDomain` (`Step.inst`). So progress excludes a failed fetch, a non-UDF
  word the decoder refuses, and a non-UDF word it reads as an instruction outside `inDomain` other
  than `svc #0`, such as `brk` (`Arm64Svc.outside_no_step`); it does not exclude a UDF word,
  `svc #0` (outside `inDomain`, with its own rule) or a fault.
  (ii) *No refused call*: no execution reaches a state whose status is
  `.Exception "unmodeled syscall (svc)"`, the successor of `Step.svc` with `SvcStep.refuse`
  (`Arm64Svc.refuse_status`).
  (iii) *No vendored fault*: no execution reaches a state with any other `.Exception _` status,
  each the successor of a `Step.inst` at which the vendored evaluator faults, among them its data faults
  (`.Exception "permission fault"`, `"alignment fault"`, `"SP alignment fault"`) and the
  `.Exception msg` of an encoding its vector evaluation refuses.
  (iv) *No UDF word*: no execution reaches a running state whose fetched word is a UDF word
  (`Step.undefined`, `SIGILL`; for `abort`, obligation O-IW);
- **effects**: stdout stays empty and stderr is always a prefix of `o`'s stderr;
- **ends**: every stopped state is `Exited c` with `exitStatus c = o.status`, or the process
  killed by `SIGPIPE` at a `write` after a delivered prefix; under the launch premise, only the
  former, with stderr equal to `o`'s;
- **terminates**: two cases, for executions whose steps all satisfy the launch premise
  (`ReadyRun`). Every finite such execution, whether or not it has stopped, has at most `bound`
  steps; and a maximal one (one no step satisfying the premise extends) ends in a stopped state,
  because a running state such an execution reaches has a step satisfying the premise. So no
  such execution is infinite, and every maximal one stops within `bound` steps.

`Arm64Run.AllReady`, which steps 2 and 3 below produce, gives the ready-run bound, a ready step at
every running state a ready run reaches and the claim at every stopped state one reaches; the
**safe** and **effects** clauses quantify over every `Step` execution, which can also reach a
refused call or a data fault, and are proved separately.

The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
The catalog lists it with `RunReady` (`Concrete/Theorem.lean:317`); whole-buffer delivery is
step 3's loop theorem, not the premise.

The proof route, each step a lemma proved once, not per image:

1. **Symbolic launch.** The entry state depends on the launch through the stack mapping and its
   contents (its extent, `sp`, and the frame with the strings, the auxiliary vector and the random
   bytes) and through the vDSO's mapping and bytes (`LinuxEntry.cellAt`). A non-interference lemma
   shows the image's code reads none of those launch-dependent bytes and uses `sp` only relative to
   itself (checked per image from the certificate's
   per-instruction footprint), so one run covers every admissible launch.
2. **Determinism up to write outcomes.** `Arm64Svc.Step` is deterministic except at a `write`
   (how many bytes it returns, an `-errno` return, or `SIGPIPE`); the launch premise leaves a
   choice there too, the count of a short write. `Arm64Run.detRun_sound` carries `AllReady` back
   across a deterministic stretch, and `Arm64Run.AllReady.write2`, at a `write` to fd 2 of a
   positive readable count at most `MAX_RW_COUNT`, branches on every delivered count `k`.
3. **The write loop.** The runtime's `concrete_rt_write_all` loop, proved once for each backend's
   loop words for every positive delivered count at each `write` to fd 2 under the launch premise
   (`Concrete/NativeImage/Arm64WriteAll.lean`).
   The write loop's theorem is `Arm64WriteAll.writeAllCall_sound`, stated with its premises in its documentation.
   Composing it, `check` must discharge each of its premises at the call: the certificate locates the frame
   the check needs, the buffer's readability comes from the image's memory at that state, and the
   continuation is the claim about the code after the loop returns (for the trap, the `_exit` call).
   Without the premise the loop may also stop on a return `≤ 0` (`RunControls.trap_epipe_possible`,
   `trap_eagain_possible`)
   or the process die by `SIGPIPE` after a delivered prefix (`trap_sigpipe_prefix_possible`).
4. **Per-image certificate.** The certificate lists the reachable instruction addresses, their
   decoded forms, a loop bound and the call targets of `write`, `_exit` and `abort`; `check`
   verifies each entry against `Arm64.decode` of the image's bytes and against the entry object's
   words (`EntryWords`), so the evidence comes from the parser and the decoder, not the
   certificate.
5. **Binding to the source.** `cert.observation` is the observation `ImageClaim.proposition`
   names for the frontend output; `nativeReference .aarch64Linux` is registered with the
   vendored model as `TargetReference.machine` (`Concrete/NativeImage/Reference.lean`), so `check_sound` discharges `ImagePremises.decoder`
   and `decodedExecution` for the checked image.

`RunControls`'s `runsQuiet` and `runsThrough` are the degenerate case of `check` (one concrete
launch, every execution under the launch premise) and stay as the regression control for steps 1 to 3.

### What the reseal's single re-pin must carry

Nothing from R-0754 so far. The implemented design keeps every sealed file's bytes:
`Concrete/Backend/Runtime.lean`, `Concrete/Backend/LLVMIR.lean` and
`Concrete/Interfaces/Contracts.lean` still render and pin `write`, `_exit` and `abort`, which the
entry object defines. `Concrete/Theorem.lean` (`NativeReferenceRegistry`, `RunReady`),
`Concrete/NativeImage/Reference.lean` (`nativeReference`),
`Concrete/Certificate.lean` (`ImageClaim`) and `Concrete/PremiseCatalog.lean` (`ImagePremiseUse`)
are not sealed, so registering the reference and reclassifying the residual image premises in
step 5 need no re-pin. The vendored model's pin needs none either:
`scripts/proofs/vendor_bytes.lean` checks the files against the upstream commit the owner decision
names in `docs/decisions.md`. If the owner wants that commit id under the seal as well, the re-pin
would carry one row for a file holding it; nothing requires it. Only the two alternatives the [entry design](no-libc-entry.md) rejects
(renaming the libc symbols; retrying on `-EINTR`) would add rows for
`Concrete/Backend/Runtime.lean`, `Concrete/Backend/LLVMIR.lean` and
`Concrete/Interfaces/Contracts.lean` to `scripts/checks/lib/stage_interfaces.sha256` and
`scripts/checks/compiler/import_fidelity_reseal.tsv`. If the reseal adopts either, those rows go
into its one re-pin, and `RunControls` and the census must be regenerated on its images.

Owed by the next round: items 2 and 3 of round 5's list, steps 1 to 5 above, and O-IW.

## Milestone 2 (2026-12-11): the checker, and what milestone 3 owes

### What exists

- **Step 1, one run for every launch** (`Concrete/NativeImage/Arm64Launch.lean`). A relation
  `Shifted` between a reference state and a launch's state (the stack pointer moved by a multiple
  of 16, memories agreeing on the image and, shifted, on a stack window, no executable byte outside
  the image) is preserved by every step of a checked reference state (`step_bwd`, `step_fwd`), for
  the census's instruction forms (`Form`, with `classify` checked against the vendored decoder);
  `safe_cover` and `ready_cover` carry the claim back through each reference step, and
  `entry_shifted` relates every admissible launch's entry state, for every choice of the vDSO's
  bytes, to one reference state per profile.
- **Steps 2 and 3**: `Arm64Run.det_step` drives the reference run; `Arm64WriteAllSafe` follows the
  write loop over every execution (every delivered count, `0`, every `-errno`, `SIGPIPE` after a
  prefix), and `Arm64Launch.writeAll_end` composes it, and the loop theorem under the launch
  premise, with the `_exit` tail at each launch's own state.
- **Step 4** (`Concrete/NativeImage/Arm64Check.lean`): `Certificate`, `check`, `check_sound` as
  stated above with one added premise (finding 1), `noAbort`, `check_entry`, `stubs_entryWords`,
  and `certify`. `check` verifies every claim of the certificate: the rows (`cert.code`) must equal
  exactly the instructions the reference run executes before its ending, with the forms the
  vendored decoder reads there, each address once, in first-visit order (so an unused, duplicated,
  conflicting or missing row is refused); the ending must be the one the run reaches (a stopped
  run requires `.stop`); the window is at most `LinuxEntry.stackExpand`; and the image's words at
  its entry must be `bl` followed by the entry object's fixed words, with the second ending's
  `write` and `_exit` calls landing on that object's stubs. The instructions of `write_all`,
  `write` and the tail after the second ending are checked by their fixed tables, not rows.
- **Witnesses** (`ConcreteChecks/NativeImage/CheckWitnesses.lean`) on the four committed images,
  with the negative controls its header lists.

### Findings

1. **`check_sound` as stated above is false without a stack premise; resolved by modelling Linux's
   stack provisioning** ([2026-12-11 ruling B](../decisions.md#decided-2026-12-11-image-process-spec-and-stack-provision)).
   Round 1's `Admissible` left the stack mapping's bottom free, so it admitted a launch whose
   mapping starts at the stack pointer, where the first store below it faults. `LinuxEntry` now
   fixes the bottom as Linux computes it (`Admissible.provisioned`, with `argsLimit`,
   `argPagesFit` and `growthFits`), `check_sound` assumes the residual environment premise
   `LinuxEntry.StackProvision` (catalog id `P_stack_provision`: the provisioned mapping reaches
   `cert.window` below the entry stack pointer), and `LinuxEntry.stackRoom_of_provision` derives
   the stack room from it; `provision_of_limits` gives the premise when the rlimit does not clamp
   `stack_expand` and the frame below the argument pages plus the window fit in it. `check`
   refuses a window larger than `stack_expand`. `CheckWitnesses.starved_launch` and
   `starved_faults` show the premise is needed.
2. **O-IW: proved at the LCB level for every registered output; at the image, stated, and proved
   per registered output given the body simulation and the table link (not proved per checked
   image: `noAbort` gives no bound on the returned word).**
   `Slice0EndToEnd.registered_returnWords` proves, for every successful registered run on an LCB
   profile, that the output's runtime input renders a diagnostic table in the input's project
   (`registered_runtimeMatches`, derived from the run through the realized chain's emit handoff,
   `Chain.route_runtimeMatches`) and that at every reachable return of the output's body the
   returned value is a word below 256 or one whose offset from 256 indexes that table, from the
   target safety of `registered_refines` (`returnWord_of_safe`, `RuntimeMatches.length`). At the
   image, the obligation is stated as `Arm64Claim.ImageReturnWords`, for the image the registered
   build links from the output (`Premises.RegistryLCBHandoffs`, which lowers and links the table
   `output.runtimeInput` renders): the image calls its `concrete_body` from `main`
   (`Arm64Claim.callSite`: `main`'s first call, whose target is the image's one `concrete_body`
   symbol, placed in an executable section, and the return site after it); that table is the one
   the image's return handler dispatches (`Arm64Claim.linkedTable`: from the reference run's first
   return from `concrete_body`, for each word `256 + i` the bytes the run's memory holds at the
   handler's `write_all` call over the extent the call writes, which must be the image's `site{i}`
   object, read through a hardened symbol table, `ElfSymbols.table`, `ElfSymbols.placedNamed`,
   `Arm64Claim.siteExtents`, and the invalid-word arm for the word after the last); a run-ready launch makes a return from `concrete_body` into the
   site (`Arm64Claim.Reaches`, false under a model that admits no launch and for an image without
   a stack demand); and at every return from `concrete_body` into the site (`Arm64Claim.BodyReturn`:
   a machine step from an instruction inside the body's extent to the site, whatever the
   instruction, not the program counter alone)
   of every execution of the machine relation from the process's entry state, in every
   environment whose launch Linux admits for the image (`Arm64Process.Admitted`: an arm64 profile
   and a launch `LinuxEntry.Admissible` for the image's headers, so the initial memory holds the
   loads' bytes at their pages; provisioned or not, stderr ready or not), `w0` is below 256 or
   indexes that table (`Arm64Claim.ReturnWords`: `∀ env, Admitted file env → ∀ p q,
   Arm64Run.Steps env.profile.pageSize (initialState file env) p → BodyReturn env.profile.pageSize
   body ret p q → returnWord q < 256 ∨ returnWord q - 256 < lines`). Over every environment it
   would be false of checked images: an environment Linux does not admit can place the vDSO over a
   load the body reads (`ReturnControls.unrestricted_refuted`).
   `Arm64Claim.returnWords_of_simulation` gives it from the table link `Arm64Claim.TableLinked`
   and the body simulation `Arm64Claim.BodySimulation` at the image's call site: such a return
   reached, and every return of every execution from an admitted launch matched by a reachable
   return of the LCB body with the same word. The simulation is not proved:
   the image's bytes come from the assembler and linker, which the theorem names as opaque tools
   (`NativeTools`), and no relation between the native `concrete_body` and the LCB body exists yet.
   Both are owed by milestone 3. On the committed images the kernel computes the call site, and on
   the LCB images the dispatched table (four lines in the `trap` image, none in the `answer`
   image); on those images a run-ready launch returns from the body into the site under the
   registered policy (`ReturnCheckControls.answerLcb_site_reached`, `trapLcb_site_reached`; the controls
   `suppressed_unreached`, `undemanded_unreached` and `trapLcb_returnWords_tight`), and
   `TableControls` refuses a redirected dispatch arm (Codex's round-6 probe), an overlapping, a
   duplicated, a gapped, an undefined, a misplaced and an out-of-section `site` symbol, and a
   handler that overwrites a line before writing it (`overwritten_refused`). For
   an image the checker accepts, `noAbort` shows no execution reaches a UDF word; that says nothing
   of the returned word.
3. **Step 5: the process specification and its registration**
   ([2026-12-11 ruling A](../decisions.md#decided-2026-12-11-image-process-spec-and-stack-provision)).
   `Concrete/NativeImage/Arm64Process.lean` states the aarch64-linux process from the image's bytes
   with its own little-endian reader, program-header walk, page mapping and initial state (none of
   `Elf64.parseWith`, `Arm64Check` or the census decoder), stepping by the vendored machine's
   `Arm64Svc.Step` and reading the observation from the exit status and stderr bytes.
   `Arm64ProcessLink` proves that for every image the reference's decoder (`Elf64.parseWith` at an
   admitted profile) accepts, the process starts in `Arm64Svc.ofEntry` of `LinuxEntry.entryState`
   (`initial_eq`, `covered`) and has exactly the decoded machine's finite executions and runs
   (`finite_iff`, `diverges_iff`). `ImageTheorem.nativeReference .aarch64Linux` registers it
   (`Concrete/NativeImage/Reference.lean`, kept out of the executable's imports),
   `aarch64LinuxPolicy` gives the launch predicates (`StackProvision`, `Admissible`, stderr
   readiness), and `Arm64Claim.imageClaim` proves `ImageClaim.conditionalStack.proposition` for an
   image `check` accepts, given a launch ready at the certificate's window, the window's bound by
   the profile's image stack bound, and that the certificate's observation reads as the Slice 0
   source semantics' observation of the program (`Slice0Source.Execution`, the semantics
   `registered_refines` is stated against). The reading is a function (`Arm64Process.Reads.unique`),
   so no uniqueness premise remains. The reference exists only at the aarch64-linux target, and the
   registry entry carries its policy (`RegisteredReference`). An image-validated receipt binding
   replays its claim through the registry (`ImageBindingReplays`, the conjunct
   `ValidatedReceiptChecks` adds to `RegistryReceiptChecks`), and a replayed claim transports to the image step's
   `Premises.SourceImageObservations` (`ImageClaim.sourceImageObservations`,
   `ValidatedReceiptChecks.sourceImageObservations`). `ConcreteChecks.NativeImage.ImageClaims`
   proves the claim for all four images on the production profile (8 MiB bound), with the source
   program read by the registered frontend and its observation computed by the kernel, replays it
   through the registry and exhibits the binding replay; its controls show the proved-stack claim
   unavailable (P_stack_provision is residual), a policy that suppresses stderr readiness or launch
   admission refused, and no claim on a target without a reference.
   (Receipt route below: as of rounds 3 to 5. The [production round](#production-image-claim-2026-12-16)
   replaced `checkReceipt` and the evidence argument.)
   The production receipt producer `Receipt.issue` gives a traced build's receipt and its
   evidence, the certificate the linked image's bytes determine, whose digest the binding records;
   the checker `Receipt.checkReceipt` (sound: `Receipt.checkReceipt_sound`) consumes both and
   decides the registered run, the native plan, the plan's trace check, the evidence (the image's
   certificate), the replay over the traced image and the receipt (the one the build and the
   evidence determine). The census issues and checks the receipts of the native runner's real
   accepted builds of `answer.con` and `zero.con`, which it accepts; refuses the `answer` build
   with the `zero` build's receipt at the receipt and with corrupted evidence at the evidence; and
   refuses at the replay the `zero` build with the `answer` image linked and the `answer` build
   with the `trap` image linked. `ConcreteChecks.NativeImage.ImageReceipt` proves the same verdicts
   for every accepted trace with those images, with every conjunct but the replay holding, the
   receipt checks refused under the image's evidence reader for every other evidence digest, and
   refused when only the registry changes or the image has no stack demand.
   Fidelity of the specification to a real Linux process is the residual premise
   `P_process_fidelity`, separate from `P_isa`; the R-0505 owner
   references the R-0754 row lists are re-pointed.
4. **Trap images: resolved by stating the claim over the Slice 0 source semantics.** Each trap
   image prints `concrete: trap: overflow at tests/slice0/trap.con:4:14 (site 2)`. Round 2's claim
   was stated over the admitted evaluator, which numbers the trap by its admitted layout index
   (site 0). The registered refinement is stated over `Slice0Source.Execution`, whose trap names
   the structural diagnostic slot the compiler emits (2 for `trap.con`), so the claim now uses that
   semantics and both trap images are claimed. No compiler or specification change was needed.
   Readiness is at the image's stack demand: the profile's 8 MiB bound is above what any
   launch's initial stack mapping provides under the model (which does not grow the stack on a
   fault). Round 4 applies the [stack-demand ruling](../decisions.md#decided-2026-12-11-image-stack-demand)
   everywhere: the target reference carries the demand the checker determines from the image bytes
   (`TargetReference.stackDemand`, `Arm64Check.stackDemand`), `LaunchReady` and `RunReady` ask a
   launch for it (so the driver-attested `ImagePremises` and R-0508's `SourceImageObservations`
   are stated at it too), and the profile's bound bounds it separately (`ImageStackAdequate`,
   `ImageClaim.proposition`).
5. **Not covered by step 5.** `P_loader` stays residual: the checked claim is over
   `platform.process`, not the `loaded` view, so the step does not discharge it. The specification
   reuses the vendored syscall model (`Arm64Svc.Step`) and the launch model of `LinuxEntry`
   (`stackPointer`, `stackBytes`, `Admissible`); its independence from the checker is in the reader,
   the loading relation and the initial state, and `P_process_fidelity` covers the reused models'
   fidelity. `aarch64LinuxPolicy.osLive` is `True`; OS liveness stays the residual `P_live`.
   O-IW at the image is stated per registered output (item 2) and owed by milestone 3.
6. **Kernel cost.** `check` on a certificate passed as `certify`'s unevaluated result recomputes
   the certificate's fields at every lookup (a 30-step run took 75 s and 6.6 GB); the witnesses pin
   each certificate as a literal and prove it equal to `certify`'s output. The witness module
   builds in 40 s at 4.2 GB.

### Milestone 3

Part A is the first item below, for LCB images. Part B is the second, for LLVM images. Part B, the
LLVM discharge of [O-IW](#obligation-o-iw-the-invalid-word-arm-is-unreachable) and the LLVM fields
and controls of the certificate format moved to slice 1
([owner, 2026-12-16](../decisions.md#decided-2026-12-16-llvm-images-slice1)). Until they land,
claims about LLVM images are conditional on their named premises.

- **Part A: per-program O-IW at the image**: prove, for every image a registered build links from a
  registered output (`Premises.RegistryLCBHandoffs`), that the image has a call site
  (`Arm64Claim.callSite`), that the rendered table is the one its return handler dispatches
  (`Arm64Claim.TableLinked`), and that `Arm64Claim.BodySimulation` holds at the site (finding 2),
  over the launches Linux admits for the image (`Arm64Process.Admitted`):
  `TableLinked output build.image ∧ ∃ body ret, callSite build.image = some (body, ret) ∧
  BodySimulation output input.project n build.image body ret`;
  `Arm64Claim.returnWords_of_simulation` then gives `Arm64Claim.ImageReturnWords`.
- **Part B, in slice 1: LLVM image equivalence (R-0754's done-when for LLVM images).** Both
  images are checked by `check` with their own certificates, so each has its own `RunsRefine`; what is owed is that the LLVM image
  gets every conclusion the LCB image gets for every input, not only the one fixed input of
  slice 0's tests. Plan: a relation between the two reference runs at the call and return of
  `concrete_body` (equal `w0` at the return, equal memory outside each body's frame), proved by a
  product walk that runs both reference states in lock step between those points with a per-image
  certificate pair. `check` does not fix the body's returned word: `RunsRefine` states the
  projected process observation (exit status and stderr), so for slice 0's input-free programs the
  body equivalence still has to be proved as equality of the returned `w0` (or of the projected
  observation at every input, once slice 1 adds inputs), from the two reference runs, not read off
  the two certificates. The proof must cover the whole image (entry, runtime, stubs), not the body
  alone, per the R-0754 row.
- **Detached certificate format (done-when (3)).** A file per image beside the executable: a
  version line; the binding fields: the digest of the image bytes, the target and profiles, the
  backend, the route (checked or unchecked), and the digests of the source and of the project the
  image was built from; for an LLVM image reached by equivalence, also the digests of the exact LCB
  image and of the LCB certificate it rests on (each digest an evidence digest, SHA-256 of a
  domain-separated preimage of the bytes, as the receipts record; 2026-12-14 ruling, below); then
  the `Certificate` fields one per line
  (observation, window, bound, ending, then `address form` rows in visit order, forms in the
  vendored assembly syntax). A Lean reader parses it into `Certificate` and refuses on any mismatch
  (any binding digest, unknown form, duplicate address); `check` runs on the parsed value, so the
  format adds no trust. Controls: a flipped byte in the image (digest), a reordered or missing row,
  a certificate bound to another source, project, route, backend or target, and a transferred LLVM
  certificate naming a different LCB image.
#### Part A, round 1 (2026-12-14): the first statement is false over the handoff

**Finding A1 (blocking for the statement as written).** The first statement above is false for every
output that any build's handoff consumes. `Premises.RegistryLCBHandoffs` constrains `build.image`
only through `NativeTools.link`, an opaque tool's attested proposition, so a handoff stays a handoff
when any image is linked in its place (`Arm64Claim.handoffs_relink`). The image with no bytes has no
call site (`Arm64Claim.callSite_empty`), so the statement "every build whose handoff consumes
`output` links an image with a call site" holds only if no handoff consumes `output`
(`Arm64Claim.siteObligation_vacuous`). `ImageReceipt.answer_siteObligation_refuted` gives the same
result for the `answer` source's registered run, at the handoff `Native.lcb_handoffs` derives from
every trace its plan accepts. The production trace check accepts relinked images too (the census's
`zero`/`answer` swap; `P_build_orchestration`). No layout lemma of the LCB emitter can repair this.
The emitter produces the body's assembly text, and an opaque runtime lowering, assembler and linker
stand between that text and the image. So `callSite` and `TableLinked` cannot be derived from the
producer. They must be read from the image's own bytes, as the checked route already reads
`check_sound`.

**Finding A2.** `returnWords_of_simulation` and `ImageReturnWords` take any `n : Models profile
aarch64`. `Reaches` is false under a model that admits no launch (`ImageClaims.suppressed_unreached`),
so a registered discharge must fix the registered policy (`aarch64LinuxPolicy.models views`).

**Plan for part A on the checked route** (each step lands separately; sizes are estimates):

1. *Restate the discharge at the checked image* (~150 lines). Keep `ImageReturnWords`. State the
   registered theorem at `aarch64LinuxPolicy.models views` for an image whose bytes the checker
   accepts (`check bytes cert = true`, `agree`). The image-validated binding already supplies both
   (`ImageBindingReplays`).
2. *`callSite` and `TableLinked` from the bytes* (~400 lines). Both functions are already computable
   from the bytes. `TableLinked` quantifies over every table that renders to `output.runtimeInput`,
   so it needs `(qbeDiagnostics ·).toUTF8` to be injective, proved outside the sealed
   `Concrete/Backend/Runtime.lean`. The check then compares `linkedTable` with the lines that
   `RuntimeMatches` gives.
3. *`Reaches` from the check* (~300 lines). Generalize `ImageClaims.returned_of` and `reached_of`
   from the fixture launch to the ready launch the image claim already assumes, using
   `RunsRefine` and the reference run's body return (`Arm64Claim.bodyReturnAt`).
4. *Every return is the reference run's* (~800 to 1200 lines). Extend `Arm64Launch`'s cover lemmas
   to every admitted launch, provisioned or not. Every state an execution reaches is either
   `Shifted`-related to a reference state or stopped by a fault whose successor is not at the return
   site. So every `BodyReturn` happens at the reference run's body return and carries that run's
   word. The body makes no `svc` (the certificate's rows), so no write outcome branches before the
   return.
5. *The word bound.* Two routes:
   - (a) The plan's route, `BodySimulation`: a decidable run of the LCB body
     (`LeanCompilerBackend.Verified.Source.step`) from the output's initial state within fuel. It
     must return the reference run's word. Its soundness gives the `finite` judgment of `LCBInput.Execution` and the
     step, and `returnWords_of_simulation` closes it (~600 lines).
   - (b) Check directly that the reference run's word is below 256 or indexes `linkedTable`. This
     gives `ReturnWords` without `BodySimulation` (~100 lines), but departs from the plan, so the
     owner must rule on it.
   (a) relates the image's word to the LCB semantics; (b) bounds it only by the table the image
   dispatches. Recommended: (a), as the plan states it.
6. *Wire into the image claim* (~300 lines). Add O-IW as a conjunct of the image-validated claim's
   replay. The premise's status changes through the catalog's equality-checked gate
   (`ImagePremiseUse` gains a discharge by the image check), not by prose. Controls go through the
   same route: an image whose handler dispatches another table (`TableControls`' redirected
   dispatch arm), an image with no call site (`callSite_empty`, the planted-`svc` image), and a
   body whose returned word does not simulate the LCB body (a patched `trap` body that returns
   `256 + n`), each refused by the check that targets it.

Landed this round: findings A1 and A2 with their theorems. Steps 1 to 6 remain.

#### Part A, round 2 (2026-12-14): steps 1 to 3 on the checked image

The coordinator accepted findings A1 and A2 and moved part A to the checked image; step 5 takes
route (a).

1. *Step 1.* `Arm64Claim.ImageReturnWords views output file` is stated for an image file under the
   registered policy (`aarch64LinuxPolicy.models views`), with no build or handoff. The body
   simulation splits into `Reaches` and `ReturnsSimulate` (`Arm64Claim.BodySimulation`), and
   `returnWords_of_simulation` takes `TableLinked`, the call site and both.
2. *Step 2.* `RuntimeTable.runtimeInput_injective` proves that `(qbeDiagnostics ·).toUTF8` is
   injective, outside the sealed `Concrete/Backend/Runtime.lean`. `ReturnCheck.tableCheckWith`
   reads the linked table from the bytes, decodes each line as UTF-8 and compares their rendering
   with the runtime input. `tableCheck_sound` gives the call site and `TableLinked` for every table
   the runtime input renders.
3. *Step 3* (as of that round; since 2026-12-16 the reach is proved from the other checks and
   `reachCheck` is removed, see [Follow-up](#part-a-follow-up)). `ReturnCheck.reachCheck` accepts an image when the final-image checker accepts the
   certificate its bytes determine and the reference launch (`ImageReplay.referenceLaunch`) is
   admissible and provisions the certificate's window. It also requires that the reference run, from
   the reference state with that window, return from the image's `concrete_body` into its call site
   within `demandFuel` steps, with the launch argument covering every state up to that return
   (`Arm64Launch.stepOk`). `follow_return` carries that run to the launch's own execution
   (`Arm64Launch.Shifted`). `reachCheck_sound` then gives `Reaches` under the registered policy for
   every image the check accepts, with no fixture launch. That generalizes `ImageClaims.reached_of`,
   which is removed. The fixture images' `Reaches` (`ReturnCheckControls.answerLcb_site_reached`,
   `trapLcb_site_reached`) now come from the check.

`ReturnCheck.imageReturnWords`: for every successful registered run on an LCB profile, an image
whose bytes `returnCheck` (the table check and the reach check) accepts against the output's runtime
input satisfies `ImageReturnWords` under the registered policy, given `ReturnsSimulate` at its call
site. That premise is the one input the check does not supply; steps 4 (every return is the reference
run's) and 5 (route (a), the fuelled LCB body run) owe it. `ReturnCheckControls` runs the check on
the committed `answer` and `trap` LCB images against their registered runs' runtime inputs (accepted)
and against each other's (refused at the table, with the reach accepted), and refuses the
overwritten-handler image at the table.

Landed this round: steps 1 to 3. Steps 4 to 6 remain, and no premise status changes.

#### Part A, round 3 (2026-12-14): step 4, parts a and b

**Finding A3 (the plan's step 4 as written is incomplete).** Step 4 assumed that an execution of a
launch that provisions less than the window either stays related to the reference run or stops at a
fault. That holds only for stores. Below an admissible launch's stack mapping, `LinuxEntry.cellAt`
places the vDSO (readable, any bytes) or a segment's page (readable, possibly writable): `vdsoOk`
and `aboveSegments` allow both to touch the stack mapping. A load of a stack slot the run never
stored therefore reads a byte the reference does not know, without a fault, and a store to a
writable segment byte succeeds and can change what a later image load reads. Step 4 also has to
cover every return, not only the first: `ReturnsSimulate` quantifies over every return of every
execution, so the executions after the reference return (the dispatch, `write_all` with its
nondeterministic `write` outcomes, and `_exit`) must be covered too. The reach run stops at the
first return.

What landed this round:

- *Step 4a* (`Arm64AnyLaunch`). The lazy reference state (`lazyState`) is `Arm64Launch.refState`
  with every window byte read-write and `lazyFree`. The vendored memory refuses loads of a
  `lazyFree` byte, and a store clears the flag. So a reference run that does not fault loads only
  bytes it stored. The relation `Loose` keeps only the window bytes that the reference stored, and
  the image bytes that no store can change. The step check `looseOk` is `Arm64Launch.stepOk` plus
  `freshOk`: a stack load reads stored bytes, an image load reads bytes no store can change, and no
  store goes through a register other than the stack pointer. `step_loose` shows that every step of
  a related launch state is a reference step to a related state, or a store that the launch's
  memory refuses, stopped at the same program counter. `entry_loose` shows that every admissible
  launch's entry state is related, with no provisioning premise. `Arm64Launch.entry_shifted` is
  split into `entry_sp`, `entry_image`, `ref_nx` and `entry_nx`, which both use.
- *Step 4b* (`ReturnCheck`). `returnsCheck` runs the lazy reference under every arm64 profile to
  the first return from the body into the call site (`returnsIn`, `looseStop`). It requires the
  same word under every profile and a return site outside the body (`retOutside`). `follow_cover`
  and `returnsCheck_sound` show that for every launch Linux admits for the image (provisioned or
  not), every return from the body into the site in every execution returns that word, given
  `NoLaterReturn`. Controls (`ReturnCheckControls`): the committed `answer` and `trap` LCB images
  are accepted, with words 42 and 257. The `answer` image with the body's `str w9, [sp]` replaced by
  `nop` (`unstored`) is accepted by the checker and the reach check, which read the zero window,
  and refused by the returns check (`unstored_refused`).

**Owed by step 4c**, consumed by `ReturnCheck.returnsCheck_sound` (round 4 discharged it by a
different route and removed the definition; see below):

```lean
ReturnCheck.NoLaterReturn bytes cert.window body ret :=
  ∀ p ∈ arm64Profiles, ∀ h, parseWith p bytes.length (readLEFrom bytes.get) = .ok h →
    ∀ q, returnsIn p h bytes.get cert.window body ret = some q →
    ∀ d t, Arm64AnyLaunch.Fits (imgAt p h) (p.userLimit - cert.window) p.userLimit d →
      Arm64AnyLaunch.Loose (imgAt p h) (p.userLimit - cert.window) p.userLimit d q t →
      ∀ u v, Arm64Run.Steps p.pageSize t u → ¬BodyReturn p.pageSize body ret u v
```

Remaining plan for step 4 as written in round 3 (round 4 replaced items 1 to 3; see below):

1. *4c-1: the run past the return* (~250 lines). Continue the returns run from the return state to
   the ending the checker reaches (`.stop`, or the entry of `write_all`). Check every state with
   `looseOk` and require no second return from the body into the site (`bodyReturnAt = none`).
   `follow_cover` extends to these states.
2. *4c-2: the write loop under `Loose`* (~500 lines). At a `write_all` ending, carry
   `Arm64Launch.writeAll_end`'s loop theorems (`Arm64WriteAll`) from `Shifted` to `Loose`. The
   frame's stores may fault in an unprovisioned launch, which stops the execution. Show that no
   state of the loop, of `write` or of the `_exit` tail returns from the body into the site: their
   program counters lie in the fixed code the ending checks, and the check requires that code to lie
   outside the body.
3. *4c-3: discharge `NoLaterReturn`* (~100 lines) from 4c-1 and 4c-2, and drop the premise from
   `returnsCheck_sound`. Step 4 is then closed: `returnsCheck_sound` states, with no premise, that
   every return in every admitted execution carries the reference word.
4. *Simplification, optional.* The reach run (zero window, `Shifted`) and the returns run (lazy
   window, `Loose`) could become one. That needs a forward step lemma for `Loose` at a launch
   whose stack mapping holds the window. It would cost about 150 lines and remove one kernel run
   per image.

Steps 5 and 6 follow as planned. Step 5 consumes the reference word that `returnsCheck` returns.
Step 6 also owes the acceptance premises: no registered route runs `returnCheck` or `returnsCheck`
today, so `ReturnCheck.imageReturnWords` takes `returnCheck output.runtimeInput bytes = true` and
`returnsCheck_sound` takes `returnsCheck bytes = some w` from the caller. Step 6 must make the
image-validated route run both checks and have its replay (`ImageBindingReplays`) supply those two
equalities.

Landed this round: step 4, parts a and b. Part c and steps 5 and 6 remain, and no premise status
changes.

#### Part A, round 4 (2026-12-14): step 4c and step 5

**Finding A4 (step 4c by a different route).** The round-3 plan for 4c continued the reference
run past the return and carried `Arm64WriteAll`'s loop theorems from `Shifted` to `Loose`
(about 850 lines). That covers only the endings the checker knows (`.stop`, `write_all`), and it
duplicates the loop proofs under a second relation. Round 4 instead bounds where every execution can
go after the return with one generic check, so it covers the dispatch, `write_all` under every
`write` outcome, the `write` stub and `_exit` without proofs specific to those routines:

- *Step 4c* (`Arm64Confine`). `confineCheck C body q` is an abstract interpreter over the image's
  code, run from the returns run's return state `q`. Its abstract state (`Abs`) holds the program
  counter, the stack pointer, `x30` if known, the 8-byte stack slots known to hold a word, and the
  stack ranges stored since the return. `Approx` relates an abstract state to a launch state. The
  launch state's words at stored, clean slots are `q`'s, and its executable words are those of `C`,
  the lazy reference state's memory, read in place of `q`'s (`code_step`, `follow_code`).
  `step_sound` gives the per-step transfer's soundness for every covered form and every `svc`
  outcome of the vendored model. `closed` is the closure check over a table of states grouped by
  program counter. `explore` is an untrusted worklist. `confineCheck_sound`: if
  `confineCheck C body q` accepts and `C`'s executable words are `q`'s, no running state an
  execution reaches from a state `Loose`-related to `q` has its program counter in the body's
  extent. `returnsWordIn` runs the check after `returnsIn`, and `returnsCheck_sound` now holds for
  every admitted launch with no premise. `NoLaterReturn` is removed.

  The check is sound, not a decision procedure. It refuses a `ret` through an unknown link
  register or another register, a store through a register other than the stack pointer, a
  branch into the body, and a worklist over `confineFuel` visits. The kernel evaluates it on the
  committed `trap` image (650 abstract states) in about 40 s at 10.8 GB.
- *Control* (`ReturnCheckControls.reentry`). The `answer` image whose `main` tests an unstored
  slot of its frame and whose trap block branches to the body's `ret`. The final-image checker and
  the reach check accept it (the zero window takes the exit path). `reentry_unconfined` shows that
  under every profile the returns run returns 42 and, within the returns check, only the confinement
  check refuses. No execution that enters the body again is exhibited.
- *Step 5, route (a)* (`ReturnCheck`). `bodyWord` runs the LCB body (`Source.step`) from its
  initial state with no arguments for at most `bodyFuel` steps. `bodyWord_sound` gives
  the `finite` judgment of `LCBInput.Execution` and the returning step. `simulateCheck body bytes` requires
  `bodyWord body` to be the returns check's word, and `simulateCheck_sound` gives `ReturnsSimulate`.
  The step took about 120 lines, not the estimated 600: `LCBInput.Execution` is a thin wrapper over
  `Source.step`. `imageReturnWords` now takes `returnCheck output.runtimeInput bytes = true` and
  `simulateCheck output.body bytes = true` in place of the `ReturnsSimulate` premise.
  `ReturnCheckControls.answer_imageReturnWords` and `trap_imageReturnWords` prove `ImageReturnWords`
  for the committed LCB images and their registered runs under the registered policy.
  `answer_trapBody_refused` and `trap_answerBody_refused` refuse each image against the other
  source's body.

Remaining (each lands separately):

1. *Step 6: wire into the image claim* (~300 lines, as planned). The image-validated route must run
   `returnCheck` and `simulateCheck` and have its replay (`ImageBindingReplays`) supply the two
   equalities `imageReturnWords` takes. The premise's status then changes through the catalog's
   equality-checked gate. Planned controls: the redirected-dispatch image, the no-call-site image,
   and a patched `trap` body returning `256 + n`. Each must be refused by the check that targets
   it. The cross-source refusals above already isolate the simulation check.
2. *Simplification, optional* (as in round 3, item 4): merge the reach run and the returns run.

Landed this round: step 4c and step 5. Step 6 remains, and no premise status changes.

#### Part A, round 5 (2026-12-14): step 6 on the receipt route

(As of round 5. The [production round](#production-image-claim-2026-12-16) replaced
`Receipt.checkReceipt` with the producer `Receipt.issue` and `checkReceipt_returnWords` with
`issue_returnWords`, on either route.)

**Finding A5 (step 6 wired at the receipt checker, not in the image claim).** The plan said to add
O-IW as a conjunct of the image-validated claim's replay and to change an `ImagePremiseUse`. Neither
fits the existing interfaces. `Certificate.ImageBindingReplays` and `ImageClaim.proposition` are
target-generic and see the input, the profile and the executable, not the registered output whose
runtime input and body O-IW compares against. O-IW is also not one of the catalog's external image
premises (`ExternalPremise`), so no `ImagePremiseUse` names it. Round 5 therefore wires the checks
into the image-validated route's checker and registers the result as a catalog discharge:

- *The route* (`Receipt.checkReceipt`). After the evidence check and before the replay, the checker
  runs `ReturnCheck.wordsCheck` on the linked image against the output of the input's registered
  checked run (`returnCheck` against its runtime input, `simulateCheck` against its body). It refuses
  with `.returnWords`. `checkReceipt_sound` now also gives the two acceptances.
  `checkReceipt_returnWords` passes them to `ReturnCheck.imageReturnWords`: the image of every build
  the checker accepts satisfies `Arm64Claim.ImageReturnWords` for that output, under the registered
  policy at the receipt's profile, with any intermediate views. No caller supplies an acceptance.
- *The status* (`Concrete.Premises.discharges`). The catalog registers `checkReceipt_returnWords` as
  the discharge of `Receipt.RouteReturnWords`. `scripts/checks/compiler/premise_catalog.lean`
  compares the theorem's type with that proposition by equality (`stageDischargeMatches`). It also
  compares the proposition with the gate's own statement (`routeReturnWordsContract`), and it
  refuses two controls. The first states O-IW from the replay check alone (`replayReturnWords`). The
  second is `ReturnCheck.imageReturnWords` offered as the proof. `concrete facts` and the trusted-base
  report print the discharge line from the catalog.
- *Controls through the route* (`ConcreteChecks.NativeImage.ImageReceipt`). Each control is refused at
  `.returnWords`:
  - `trapImage_refused`, the wrong table: the `answer` build linking the `trap` image is refused by
    the table check, and the reach check accepts. The simulation check refuses this pair too
    (`ReturnCheckControls.trap_answerBody_refused`), so the control does not isolate the table check.
  - `otherSource_refused`, a body that does not simulate: the `zero` build linking the `answer`
    image passes the table and reach check, and the simulation check refuses it.
  - `reentryImage_refused`: the simulation check refuses `reentry`, through its returns check, and
    so does the combined checker. The table check, which runs first, also refuses `reentry` (no
    theorem states this), so the control does not isolate the simulation check. The controls exhibit
    no execution of `reentry` that enters the body again.
  - `unnamedImage_refused`, no call site: the `answer` image with `concrete_body` renamed is refused
    by the table check. The simulation check needs a call site too, so the control does not isolate
    the table check.

  The replay check also refuses the first two. It accepts `reentry` and `unnamed`, so without the
  O-IW checks the receipt checker would accept those two.

What step 6 does not cover: `concrete build` does not issue the image-validated receipt (as before),
and only the checked route's runs are traced. The receipt checker therefore discharges O-IW for the
images of checked-route builds. The committed `trap` image, from the unchecked route, has O-IW only
through `ReturnCheckControls.trap_imageReturnWords`.

<a id="part-a-follow-up"></a>**Follow-up (ISS-0185).** None of these affects the soundness theorems, which quantify over every
accepted input:

1. *Isolating controls.* Done on 2026-12-16 for the table and simulation checks
   (`ImageReceipt.wrongTable_refused`, `unconfinedImages_refused`). No image can isolate the reach
   check: an image that the returns check accepts, and whose certificate's window the reference launch
   provisions (the replay check requires it), has the reach (`ReturnCheck.returnsCheck_reaches`). So
   the check is removed, and `imageReturnWords` takes the provisioning in its place.
2. *Missing negative controls.* Done on 2026-12-16: a body that never returns
   (`ImageReceipt.unreturnedImage_refused`, refused by the table and simulation checks), the
   freshness check (`Arm64AnyLaunch.freshOk`) on a load through a register other than the stack pointer
   (`unfreshImage_refused`), and the two confinement refusals (a store through a register other than
   the stack pointer, and a `ret` whose target is not known; `unconfinedImages_refused`).
3. *Scope of the discharge.* Generic binding replay (`Certificate.ImageBindingReplays`) does not run
   the O-IW checks, and the replay check alone accepts `reentry` and `unnamed`. A consumer
   that needs O-IW must use `Receipt.issue_returnWords`.
4. *Duplication.* `ReturnCheck.bodyRun` is a second evaluator beside the LCB library's
   `Source.evaluateFunction`; `Arm64Confine.mem_of_lookup` proves its lookup fact by its own
   induction. The reach check's second certificate check and second run are gone with it.

Landed this round: step 6. Part A of milestone 3 is complete.

### Milestone 3, part C (2026-12-14): the detached certificate

**What exists.** `Concrete/NativeImage/CertificateFile.lean` (with the text layer
`CertificateText.lean`) defines the file, its writer `write`, its reader `parse`, the reader
against an expected binding `read`, the verifier `verify` and the driver's writer `issue`. The
format is ASCII lines of space-separated tokens, each line ended by a newline: the version line
`concrete-image-certificate 2` (version 1, until 2026-12-16, wrote `checked` as every image's route); the binding (`image`, `target`, `profiles`, `backend`, `inventory`,
`route`, `source`, `source-path`, `project`, `lcb-image`, `lcb-certificate`); the `Certificate` fields
`observation`, `window`, `bound`, `ending` and `rows`, one per line; then one
`row <index> <address> <form>` line per row in visit order. A form is written as the vendored
instruction it stands for (`Form.toInstr`): the `Arm64.Instr` constructor's name and its fields in
order. The vendored model has no textual assembly, so this is its abstract syntax written out;
`parseInstr_formSyntax` proves the text names exactly that instruction, and the reader recovers
the form by `classify`.

The digests are evidence digests (`Digest.sha`, SHA-256 of a domain-separated preimage), not raw
SHA-256 of the bytes (ruling of 2026-12-14: they stay domain-separated, consistent with the
receipts): the image in the `executable` domain (equal, for an image read from a file, to the
receipt's executable digest, `imageDigest_ofByteArray`), the source in the `source` domain (the
build identity's), the project as its manifest identity (`absent` in single-file mode), and, for a
transfer, the LCB image (`executable`) and the bytes of its certificate file (`evidence`). So
`sha256sum` does not reproduce the `image` line. A further line with the raw SHA-256 of the image
was not added: it would bind nothing the `image` digest does not, and every control would hash the
image twice in the kernel. `source-path` records the bytes of the source's path
(`Stages.Input.path`), which the build identity also binds. `profiles` records the page sizes of
`Elf64.arm64Profiles`, the profiles `check` runs under.

**Backend (rounds 3 to 5).** It comes neither from the caller nor from a label. The verifier
derives the backend from the image's code (`ImageBackend.imageBackend`): the one backend whose
`concrete_rt_write_all`, the instruction tables `check` compares at a `writeAll` ending, with the
`write` stub its `bl` reaches, is at some address, any address, of the image loaded under one of the
arm64 profiles `check` runs under (`imageBackend_iff`, over `Holds`). The search is over the
word-aligned addresses of the executable segments' mapped pages below where the file ends
(`codeAddresses`, exactly that interval by `mem_codeAddresses`), not over the segments' own file
ranges: the loader maps whole pages, so file bytes on either side of `[p_vaddr, p_vaddr + p_filesz)`
run too (the round 4 review's counterexample). `decodedAt_mem` proves that every address where an
instruction decodes is searched. The four committed images all hold
it, `answer` too, whose run never calls it (the controls' `*_backend`); that every image a backend
builds holds it is not proved, and an image holding neither code, or both, is refused
(`.backend`). Three labels are compared with the derived backend: the inventory's, the
`backend` line's and the ending's. The verifier is given the bytes of the build's published
`sha256sum` inventory (`<backend>.link.sha256`, `Native.Trace.inventory`), whose digest the binding
records (`inventory`, in an `inventory` evidence domain). The one backend whose image name
(`llvm.exe`, `lcb.exe`) it lists with the raw SHA-256 of the image's bytes
(`CertificateFile.listedBackend`; neither name or both: `.inventory`) must be the derived one
(`.mislabelled`). So must the certificate's `backend` line (`.binding .backend`) and the backend of
a `writeAll` ending (`.ending`). `CertificateFile.verify_backend` proves, for all inputs, that
`verify` accepts only when all three are the derived backend. The publication and the verifier
render an inventory line with one function (`NativePolicy.inventoryLine`), and
`Native.inventory_lists` proves that the inventory `concrete build` publishes lists every built file
named as a backend's image and within SHA-256's length bound (`listedDigest` gives a digest).

Two limits remain. The inventory is not authenticated: nothing is signed, so whoever rewrites the
image, the inventory and the certificate together, consistently with the image's code, is accepted.
And the derived backend is a fact about the code the image holds, not about who wrote it: an image
assembled by hand with the other backend's `write_all` in place of its own reads as the other.

**Route (2026-12-16, format version 2).** The `route` line is the compilation route
(`Interfaces.Route`) of the registered run the image was built from: the committed `trap` images are
certified `route unchecked`. Neither the image nor the inventory records the route, so, like the source
and the project, it is an input of the verifier (`CertificateFile.Claim.route`), and a file that names
another route is refused (`.binding .route`). `concrete build` writes its selection's route.
`concrete verify-image` expects `checked`, the one route `concrete build` selects. `verify` alone does
not show that the image was built on the route: the producer of the image-validated receipt runs the
selection's route and compares the image with that run's output (`Receipt.issue`).

**Proved.** `parse_iff`: `parse text = .ok f` exactly when `f`'s rows have distinct addresses and
`write f = text`, so `parse` and `write` are inverse bijections between the texts the reader
accepts and the files with distinct addresses (from `parse_write`, `write_parse` and
`parse_nodup`). `Arm64Check.check_nodup`: every certificate `check` accepts has distinct addresses,
so `read_write_of_check` gives the round trip for every certificate `check` accepts. `read_sound`;
`verify_sound`: what `verify` accepts is, with no transfer, a certificate `check` accepts on the
image, read from exactly `write` of it under the binding the inputs determine, whose route is
the claim's, whose inventory digest is the given inventory's, and whose backend is the one the image's
code shows and the one under whose image name that inventory lists the image's SHA-256, and whose
expected observation reads as (`Arm64Process.Reads`) the observation the source semantics makes
(`Slice0Source.Execution.observes`) of the program the registered frontend reads from the bound
source (`Certificate.SourceProgram`); `verify_transfer`: `verify` refuses every transfer;
`verify_issue`: `verify` accepts what `issue` writes. The reader refuses text that is not lines of
tokens or has bytes after the last newline (`.text`), missing fields, a wrong version, a number of
row lines other than the `rows` count, a row out of order, a repeated address, an instruction
that is not a form, any other text that is not the writer's output of what it read (leading
zeros: `.noncanonical`; doubled spaces, upper-case hexadecimal digits and carriage returns are
refused earlier, at their line, as `.malformed`, or `.form` among a row's instruction tokens), and every binding field other than the
expected one. The reader splits text in tail position (`CertificateText.pieces`, by `splitOnGo`,
equal to the `splitOn` form by `pieces_eq`), with no compiler substitution. Its repeated-address check is a list search, quadratic in the number
of rows; a set would need its own membership lemmas in the round trip and is not used.

**Driver and verify path.** `Native.certificateRecord` writes, beside each image
(`<backend>.exe`), either `<backend>.cert`, the text `issue` writes for an aarch64-linux image
with the loaded source, the project's manifest identity and the build's published inventory, or
`<backend>.cert-refused`, a note `no certificate: <reason>`: on another target, `target not
supported by the checker`; on aarch64-linux, the reason `issue` refuses (no certificate the
image's bytes determine, `check` refuses it, or its observation is not the source's). The note is
in the output directory, not on standard output or standard error, whose contents the CLI tests
pin. `Native.prepared_names_safe`: the inventory `prepare` hands to publication (`Native.prepared`:
the plans' outputs, the runtime premise receipt and each image's certificate or note) is of safe,
pairwise distinct names, whatever each certificate's outcome; `buildSelection` returns the
accepted builds with the equation tying them to the selection's plans (`Native.PlannedBuilds`).
`concrete verify-image SOURCE.con IMAGE CERTIFICATE INVENTORY [--lcb LCB-IMAGE LCB-CERTIFICATE]`
(`Native.verifyImageCommand`, in both the development CLI and the packaged one, `nix/PackageCli.lean`),
where `INVENTORY` is the build's `<backend>.link.sha256`, loads the source as `concrete build`
does and runs `verify`; it takes no backend and no route, and expects the `checked` route.
That is compiled code, so its verdict rests on `P_lean_compiler`; the development CLI then has the kernel
check an LCB image (`VerifyCommand.imageVerdict`, round 4 below). It is another command than
`concrete verify OUTPUT-DIRECTORY SOURCE.con` (the 2026-12-09 bar, item 4), which has the kernel
replay a publication's driver-attested receipts and check the LCB image that has an image-validated
receipt (`Native.Verify.lcbImage`), and reproduces the other files in compiled code, `<backend>.cert`
or `<backend>.cert-refused` among them (`Native.Reproduce.checkImageRecords`).

**Controls** (`ConcreteChecks/NativeImage/CertificateFileControls.lean`, the real writer and
verifier on the committed images): the four images' texts written by `issue` and accepted, each
with its source's observation; refused, each for its own reason: the `answer` LCB image claimed as
the `trap` source's, by `issue` and by `verify` (`.observation`); ELF padding byte 9 changed, which
`check` still accepts, at the digest (`.binding .image`), and the original image with the flipped
image's inventory, which does not list it (`.inventory`); two rows swapped (`.order 0`) and the
swapped certificate rewritten (`.check`); a row deleted (`.count`) and the certificate without it
rewritten (`.check`); the `trap` source's bytes at the `answer` path (`.binding .source`); the
`trap` source's bytes at another path (`.binding .path`); a project whose manifest the resolver
admits (`.binding .project`); another route, backend, target and profile set (`.binding` at that
field); the round 3 review's counterexamples, the `answer` and the `trap` LCB image each with an
inventory naming it `llvm.exe` and a certificate relabelled to agree with it, by `issue` and by
`verify` (`.mislabelled`; every other check passes, `answer_only_label` and `trap_only_label`); the
faithful `answer` LCB certificate with that inventory (`.mislabelled`); the round 2 review's probe,
the `answer` LCB certificate relabelled `backend llvm` and `route unchecked`
(`.binding .backend`); the `trap` LCB certificate with its ending at LLVM's `write_all` (`.ending`);
the `answer` LCB image with one byte of its unreached `write_all` changed, which `check` still
accepts (`.backend`); the round 4 review's counterexample, the `answer` LCB image with LLVM's
`write_all` written into its executable segment's page, all but the first byte past the segment's
file range, by `issue` and by `verify` (`.backend`; every other check passes,
`both_bodies_only_backend`); the `answer` LCB certificate with an inventory listing the image under both
names (`.inventory`) and with one more line in its inventory (`.binding .inventory`); a transfer naming the `answer` LCB image with those files, and one naming the `trap` LCB
image with the `trap` files (`.transfer`); the first verified without the LCB files
(`.binding .lcbImage`); and the reader's refusals listed above.

**Not done here.** Part B fills `Transfer` from an equivalence proof and verifies it; until then
`verify` refuses every transfer (`.transfer`), and no producer writes one.

**Tracked follow-up (ISS-0186).** From the round 3 and 4 reviews, none of them an
input the verifier wrongly accepts:
- done on 2026-12-16: the census runs `verify-image` on real builds' files with the inventory each
  build publishes, and `flipped_digest_refused` varies the image digest alone;
- derive the length bound `inventory_lists` takes as its `listedDigest ... = some d` hypothesis from
  the production route, and prove that `issue` gives a genuine build's image the build's backend;
- done on 2026-12-16: the `route` field is the compilation route, with route-substitution controls
  (`CertificateFileControls.unchecked_as_checked_refused`, `ImageReceipt.otherRoute_refused`).

### Production image claim (2026-12-16)

Scope ([owner, 2026-12-16](../decisions.md#decided-2026-12-16-llvm-images-slice1)): LCB images on both
routes, and the stack bound and wording for LLVM images. Each done-when clause of R-0754's slice 0,
before and after this round:

| Clause | Before | Now |
|---|---|---|
| (1) an accepted image refines the source observation on every modeled launch; inhabited launch and readiness; safe prefixes; normal exit or trap | met | `Arm64Check.check_sound`, `ImageReplay.replayCheck_sound`; witnesses `ImageClaims.production_claims`, `CheckWitnesses.*_inhabited`, `ImageClaims.*_ready`; short writes `RunControls.trap_lcb_short_write_ready` |
| (2) the image theorem discharges the image step of the end-to-end claim through `nativeReference`, `ImageClaim` and `imageValidated` receipts | gap: `concrete build` issued no such receipt, and no theorem composed one with the end-to-end claim | `Receipt.issue`, published by `Native.imageReceiptRecord`; `Receipt.issue_sound`, `Receipt.issue_image`, `Receipt.issue_bytes_image`, and for the published `lcb.exe` `Native.lcb_exe_image` |
| (2) remaining premises classified and named | met | `ImagePremiseUse`, `PremiseCatalog`; an issued receipt lists its own (`Receipt.openPremises_eq`) |
| (2) the stack bound of each image decoded from that image; the receipt states whether `P_image_stack` is discharged | LCB gap with the receipt above; LLVM: the bound only | LCB: `conditionalStack`, `P_image_stack` listed open (`Receipt.issue_stackStatus`). LLVM: `Arm64Check.stackDemand` reads the LLVM image, and an accepted `llvm.cert` records the bound as its window; its receipt lists `P_image_stack` open and no field carries the bound (slice 1, finding P3) |
| (3) detached certificate per published LCB image, replayed offline, bound to source, project, route, backend and target; the listed refusals | gap: the certificate did not bind the compilation route, and the planted-call and altered-runtime controls ran on LLVM images (ISS-0185, ISS-0186) | met: the certificate's `route` line is the compilation route (format version 2), and an issued receipt and its certificate name one project, source and route (`Receipt.issue_agrees`). Substituted image `CertificateFileControls.flipped_digest_refused`; another source, project, route, backend or target `CertificateFileControls.other_*_refused`, `unchecked_as_checked_refused`; on LCB images, a planted system call `ImageReceipt.plantedSvc_refused` and altered runtime bytes `ImageReceipt.alteredRuntime_refused`. "Kernel-checked": `concrete verify` has the Lean kernel check `Native.Verify.lcbImage p = true` of the exact published `lcb.exe` and `lcb.cert` (`Native.Verify.lcbImage_sound`), and so does the development CLI's `concrete verify-image`, for an image any `concrete` published, the installed one included; the receipt, written before that by compiled code, records the image as compiler-checked. The kernel refuses a planted call, altered runtime bytes, another source and a widened certificate (the census's `--kernel` controls); `ImageClaims.suppressed_admission_refused`, `ImageClaims.suppressed_readiness_refused` |
| (4) checked-success and unchecked-trap witnesses, both checked directly | gap: the receipt route traced only checked runs | `ImageReceipt.answer_accepted`, `ImageReceipt.trap_accepted`; the census runs the record functions of `concrete build` on both real builds |
| (5) LLVM claims say conditional and not independently checked | gap in the report and `concrete facts` | `Premises.imageObligation`, the trust report's gap list |

**One producer for (2) and (4).** The route was a parameter everywhere except in the old receipt
checker, so the producer takes the driver's `Selection`, on either route. The old checker
(`checkReceipt`, its evidence argument and its theorems) is gone.

**Finding P1 (a file of its own).** The image-validated receipt is `lcb.image-receipt`, beside the
driver-attested `lcb.receipt`, not in its place: `lcb.receipt` is what `Native.Verify.lcb` replays on
every target. `concrete verify` compares `lcb.image-receipt` with the bytes compiled code derives
(`Reproduce.checkImageRecords`), so that the file is this build's receipt rests on `P_lean_compiler`; that
the image passes the checks the receipt claims is the kernel's verdict (below). A refused image has
`lcb.image-receipt-refused`, which gives the reason; its claim is the driver-attested receipt's, with
the LCB-path premises.

**One build, one project, one route (round 2, 2026-12-16).** A selection holds its loaded build with
the proof that its resolution is the resolver's of the manifest bytes it holds
(`Driver.Loaded.resolved`), so the certificate's claim, the receipt's identity, the profile's limits
and the registered run read one project. `issue_agrees` states that the issued receipt and the
certificate file name the same project, source and route, and `issue_bytes_image` keeps the manifest's
resolution and the run on the bytes read. The certificate is the one the image's bytes determine
(`Arm64Check.certificateOf`), not only one `verify` accepts.

**What the receipt records (record format 9).** The final-image node of an image-validated receipt
carries the evidence `EdgeEvidence.compilerChecked`: compiled code makes the image's checks when
`concrete build` writes the receipt, so `kernelChecked` would be false of it, and a later kernel check
does not change the file.

**The kernel's check of the published image (round 3, 2026-12-16).** For a publication that holds
`lcb.image-receipt`, `concrete verify` (and, since round 4 below, the development CLI's `concrete
verify-image` for an LCB image) has the Lean kernel check the theorem
`Native.Verify.lcbImage p = true`, where `p` holds the published `lcb.exe`, `lcb.cert` and
`lcb.link.sha256` and the source, manifest, path, route and target as literals
(`Concrete/Native/VerifyLcbImage.lean`, `Concrete/Native/LcbImageCommand.lean`). The term says that
`CertificateFile.issue` writes the published certificate for that image and source, the registered run
succeeds, the image's code shows the LCB backend, and the O-IW checks and the replay check accept the
image. `lcbImage_sound` derives from it
what `issue_bytes_image` and `issue_returnWords` state, with no premise about the compiled producer;
`lcbImage_of_issue` says that every build with an issued receipt satisfies it. The kernel evaluates all of
the term, the SHA-256 digests of the image included. It is not given `lcb.image-receipt`: the digests, pins
and graph of that file are compared in compiled code.

Cost: evaluated as written, the term recomputes each value at every use (`trap` was stopped after eight
minutes at 78 GB). The proof (`lcbImage_of`) compares each value with a literal once and gives each piece
its own declaration, whose memory the kernel frees. On `x86_64-linux`, `answer` takes 41 s and the largest
program of `tests/slice0` that `concrete build` publishes (`bindings`) 56 s, both under 4 GB; the
unchecked images of `trap` and `bindings` take 178 s and 222 s, at 5.6 and 5.9 GB. So the check is part of
`concrete verify`, not a command of its own. It does not fit every image (2026-12-17, ISS-0201): the kernel
does not decide the largest unchecked image, `twelve_site_last_trap` (11,376 bytes, certificate 35,869),
within its budget, after 15 minutes and at 52.8 GB (1000 MiB each); the same program without its twelfth addition, which
`concrete build` accepts (3,240 bytes, certificate 10,064), take 148 s and 9.2 GB. Of larger accepted
programs, 24 additions each bound by a `let` are checked and 32 are not decided
([measurements](../../Concrete/Native/LcbImageCommand.lean)).

**A release audit (2026-12-30).** The kernel's check runs nightly and for every release, not on every landing
([owner](../decisions.md#decided-2026-12-30-kernel-replay-release-audit)). `concrete verify --compiled` and
`concrete verify-image --compiled` evaluate the same term in compiled code; they accept the 32-`let` program the
kernel does not decide.

**The backend, and an image the installed compiler published (round 4, 2026-12-17).** Two gaps of the
round 3 review:

- `CertificateFile.issue` writes a certificate for either backend, so round 3's `lcbImage` was true of the
  `answer` LCB image with LLVM's `write_all` in the place of its own, which its run does not reach, and an
  inventory naming it `llvm.exe`. The term now requires the LCB backend, and `lcbImage_sound` concludes it.
  The producer's builds satisfy it with no new premise: `Receipt.issue_backend`, since the inventory of an
  accepted LCB build names no `llvm.exe` (`Receipt.inventory_not_llvm`).
- `concrete verify` refuses a publication of the installed compiler, whose receipt records another
  executable. The development CLI's `concrete verify-image` reads no receipt. It now has the kernel check
  `lcbImage` of an LCB image after the compiled verifier accepts it, in a copy of its own library. It is
  the same command with the same arguments; it takes about 45 s for `answer`, where it took none, and
  refuses an image that passes the compiled verifier and fails the term. `concrete verify`'s identity
  check is unchanged, and the installed CLI's command stays compiled only. `verify_controls.lean` runs its
  controls on the aarch64-linux publication, and an aarch64 CI job (`nix-package`; since 2026-12-30
  `installed-image-replay` of the kernel audit) runs them on one the installed CLI made (`--installed`).

**Nothing assumes a check accepted.** `issue` runs `CertificateFile.verify` on the exact text of
`lcb.cert`, compares its certificate with the one the image determines, and runs the image checks on
the traced image. `issue_image` has one premise, that `issue` gave
the file. The assembler, linker, LCB lowering, runtime, trap rendering and image decoding premises
(`Premises.RegistryLCBPremises`) are not premises of it. `P_loader` stays open, as item 5 of round 3
says: the claim is over the specification's process, not the loader view.

**Finding P2 (what ran where).** The certificate and receipt exist for aarch64-linux images only. The
development CLI takes its target from `CONCRETE_NATIVE_TARGET`, and the freestanding aarch64-linux link
needs no target libc, so on an x86_64-linux host `verify_controls.lean` runs `concrete build` and
`concrete verify` end to end at that target: the receipt must be issued and the kernel must check the
image. The same controls' refusals of a changed or renamed `lcb.image-receipt` run on the host's own
target, so on an issued receipt they need the aarch64 CI job, where a note in the records' place fails.

**Finding P3 (the LLVM stack status; slice 1).** An LLVM receipt's stack status belongs to slice 1, with
the LLVM image check it needs
([owner, 2026-12-16](../decisions.md#decided-2026-12-16-llvm-images-slice1)). Slice 0 builds nothing for
it. The proposal below is kept for that work. Both image claims,
`conditionalStack` and `provedStack`, include `ImageCorrect`, which slice 0 does not claim of an LLVM
image. So an LLVM receipt can record neither, and today its stack status is only `P_image_stack` in the
driver-attested receipt's open premises, without the number. The proposal is a claim about the stack
alone, recorded beside the driver-attested binding and replayed against the exact image:

```lean
inductive StackStatus | stated | discharged

structure ImageStackClaim where
  demand : Nat
  status : StackStatus

def ImageStackClaim.proposition {Env : Type} {profile : ImageTheorem.Profile}
    {reference : TargetReference Env profile.target} (claim : ImageStackClaim)
    (n : NativeModels Env profile reference) (exe : ByteArray) : Prop :=
  reference.stackDemand exe = some claim.demand ∧ claim.demand ≤ profile.maxImageStackBytes ∧
    match claim.status with
    | .stated => True
    | .discharged => ImageStackAdequate n exe
```

It says nothing about the program the image runs. On aarch64-linux only `stated` is available for an
image with a positive demand, since some admitted launch provisions less
(`ImageClaims.provedStack_unavailable` for the `answer` LCB image). It changes the receipt format, so it
needs its own format number. LLVM receipts are unchanged.

**What remains of slice 0's clauses.** The first run of the publication end to
end on the aarch64 CI job (P2). `[policy] max-stack-bytes` is compared with the decoded demand of each linked
image before publication (`Native.admitStack`, `Premises.stackBudgetStatus`).
