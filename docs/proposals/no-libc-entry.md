# R-0754 round 5: the no-libc entry for checked aarch64-linux images

Status: designed in round 5 and implemented in round 6 (2026-12-10) as recommended, with no sealed
file edited: `Concrete/Native/Entry.lean` renders the entry object, `Concrete/Native/Policy.lean`
has the freestanding aarch64-linux platform, and the committed aarch64-linux images are built
with it. The checker obligations below stay open; the
[decoder plan](final-image-decoder-plan.md#round-6-2026-12-10-what-exists-the-general-theorem-and-the-re-pin)
places them. It carries out item 1 of the [2026-12-10 owner decision](../decisions.md#decided-2026-12-10-libc-target):
checked slice-0 Linux images link no libc, but a Concrete-owned `_start` with direct `write` and
`exit_group` system calls. Static musl stays pinned for development comparison and later hosted
slices ([R-0621](../../ROADMAP.md#r-0621), R-0705). The system-call relation the checker reasons
with is `Concrete.NativeImage.Arm64Svc.SvcStep` (`Concrete/NativeImage/Arm64Svc.lean`).

## What links the image today

- The runtime entry is rendered by the sealed leaf `Concrete/Backend/Runtime.lean`: QBE text for
  the LCB backend (`qbeDiagnostics`) and LLVM items for the LLVM backend (`llvmDiagnostics`).
  It defines `main`, which calls `concrete_body` and decodes the result word. It calls three libc
  symbols: `write` (the stderr loop `concrete_rt_write_all`), `_exit` (status 134 after a trap
  line) and `abort` (after `invalidLine`, on a word that encodes nothing). The sealed
  `Concrete/Backend/LLVMIR.lean` renders the LLVM declarations of the same three symbols
  (`Global.write`, `.exit` → `@_exit`, `.abort` → `@abort`).
- `Concrete/Native/Plan.lean` assembles `lcb_body.s` and the runtime (`lowerRuntime` lowers the
  QBE text in process with LCB's own AArch64 emitter) with the pinned clang integrated assembler.
- `Concrete/Native/Policy.lean` links `-static --build-id=none` with musl's `crt1.o`, `crti.o`,
  the objects, `libc.a` and `crtn.o` (`Policy.linkInputs`, `Platform.orderedLinkInputs`); musl's
  `crt1.o` supplies `_start`, and `exit` runs after `main` returns.

## Recommendation: a Concrete entry object that defines `_start`, `write`, `_exit` and `abort`

One fixed assembly text, the **entry object**, is rendered by a new, unsealed compiler module
(`Concrete/Backend/Entry.lean`, say) and assembled with the same pinned assembler as the body. It
defines the libc symbols the sealed runtime already calls, so the runtime's text does not change:

```text
        .text
        .globl _start, write, _exit, abort
_start: bl    main              // 0x94000000 + R_AARCH64_CALL26 main
        movz  x8, #94           // 0xd2800bc8   exit_group(x0)
        svc   #0                // 0xd4000001
        udf   #0                // 0x00000000   never reached
write:  movz  x8, #64           // 0xd2800808   write(x0, x1, x2)
        svc   #0                // 0xd4000001
        ret                     // 0xd65f03c0
_exit:  movz  x8, #94           // 0xd2800bc8
        svc   #0                // 0xd4000001
        udf   #0                // 0x00000000   never reached
abort:  udf   #0                // 0x00000000
        .section .note.GNU-stack,"",%progbits   // no executable stack (empty)
```

Every word above except `bl`'s relocated offset is fixed. The vendored decoder was run on them in
this round: `0xd2800808` and `0xd2800bc8` decode to `moveWide W64 MOVZ x8 64` and `… 94`,
`0xd4000001` to `svc0` (`Arm64Svc.decode_svc0`, proved by `decide +kernel`), `0xd65f03c0` to
`ret x30`, and `0x00000000` to nothing. When the module is written, each of these becomes a
`decide +kernel` lemma next to the text, so a change to the text fails the build.

**Who emits what.**

| Symbol | Emitted by | Called by |
|---|---|---|
| `_start` | the entry object (Lean-rendered text, fixed per target) | the kernel, as `e_entry` |
| `main` | unchanged: the sealed runtime text (LCB lowering or LLVM) | `_start` |
| `concrete_body` | unchanged: LCB or LLVM | `main` |
| `write` | the entry object: `write(2)` as a bare `svc` | `concrete_rt_write_all` |
| `_exit` | the entry object: `exit_group(2)` | the trap arms of `main` |
| `abort` | the entry object: `udf #0` | the invalid-word arm of `main` |

The assembler and linker stay outside the trust base: they are producers, and R-0754's checker
reads the final image. It must find, at `e_entry` and at each call target of the runtime, the
words the entry module's lemmas name, and refuse the image otherwise. "Bytes from our own Lean
backend" is met in the strongest form available without a Lean ELF writer: the bytes are fixed
by Lean text, and the only assembler choice, `bl`'s offset, is re-checked in the image. Moving the
encoding itself into LCB (emitting `.inst` words) would remove nothing from the trust base,
because the checker re-reads every word either way.

**Contract of the three stubs.** They keep libc's calling convention (arguments in `x0`–`x2`,
result in `x0`, `x30` the return address), so the sealed callers are correct against them. They
differ from libc in three places, none visible to the runtime:

- `write` returns the kernel's word: `-errno` on failure, not `-1` with `errno` set. The runtime
  tests only `k ≤ 0` (`%bad =w cslel %k, 0` / `icmp sle`), and both conventions make that test
  true on every failure and false on every positive count.
- `_exit` is `exit_group`, which is what musl's `_exit` calls. The process has one thread, so the
  two are the same.
- `abort` executes an undefined instruction (Linux delivers `SIGILL`), not `raise(SIGABRT)`. It
  is reached only on a result word that encodes nothing, which the producer must never return:
  the image theorem carries the obligation that this arm is unreachable (obligation O-IW in the
  [decoder plan](final-image-decoder-plan.md); `RuntimeMatches` alone does not establish it).
  `SIGILL` keeps it distinguishable from every defined outcome (all defined outcomes are exits),
  and the machine models it as that signal: `Arm64Svc.Step.undefined` takes every UDF word
  (`0x0000xxxx`) to status `.Signaled 4`, never an exit.

**Failure of the link instead of a silent libc.** With `-nostdlib`, any symbol neither the body,
the runtime nor the entry object defines (an LLVM `memcpy`/`memset` lowering, a compiler-rt
helper) is an undefined-symbol link error, not a quiet libc import. The LLVM backend's slice-0
images either link under this rule or are refused before the checker runs.

## Result-word convention (unchanged)

`concrete_body` returns a 32-bit result word `w` in `w0` (`Concrete/BIR.lean`, the runtime
entry docstring):

1. `w < 256`: `main` returns `w`; `_start` passes `x0` to `exit_group`. AAPCS64 leaves the upper
   32 bits of `x0` unspecified for a 32-bit return, and the kernel truncates the code to `int` and
   reports `code & 0xff`; `Syscall.exitStatus` (`code mod 256`) is exactly that observation, so
   the upper bits never matter.
2. `256 ≤ w < 256 + n`, `n` the number of diagnostic sites: `main` writes the site's
   newline-terminated line `w - 256` to fd 2 with `concrete_rt_write_all`, then calls
   `_exit(134)`. 134 is `ConcreteSpec.Observe.Observation.status` of `trapped` and `aborted`
   (ConcreteSpec/Spec/Observation.lean:47), so a trap and the program's own `abort()` are exits
   with status 134, never a signal. Diagnostics reach fd 2 in program order: there is one line per
   run, and the loop writes it front to back.
3. Any other word: `invalidLine` to fd 2, then `abort` (above), which ends in `SIGILL`. Nothing
   proved so far makes this arm unreachable: `LCBInput.RuntimeMatches` constrains the diagnostic
   table and the rendered runtime input, not the word the body returns (replacing the whole body
   preserves it). The obligation that ties the body's result word to the linked table on both
   backends, and the step that discharges it, are O-IW in the
   [decoder plan](final-image-decoder-plan.md).

## Writes to fd 2: short writes, `EINTR`, permanent failure, `SIGPIPE`, blocking

The sealed loop (`concrete_rt_write_all`) advances by `k` on `k > 0` and stops on `k ≤ 0`.

- **Short writes** are handled: `SvcStep` admits any `0 < k ≤ count` (`WriteOutcome.Allowed`),
  and the loop resumes at `p + k`.
- **`EINTR`** is returned by Linux only when a signal handler ran. The entry object installs none.
  `SvcStep` is wider: it admits every `-errno` with `1 ≤ errno ≤ 4095`, `EINTR` included.
- **Permanent failure** (`EBADF`, `ENOSPC`, `EAGAIN` on a full non-blocking pipe or when a
  socket's `SO_SNDTIMEO` expires, `EPIPE` when `SIGPIPE` is ignored) or a zero-count return stops
  the loop; the process then exits 134 with a truncated line (`RunControls.trap_epipe_possible` and
  `RunControls.trap_eagain_possible` run the `trap` image's write returning `-EPIPE` and `-EAGAIN`:
  stderr empty, exit 134).
- **`SIGPIPE`.** With no libc, `SIGPIPE` keeps its default disposition, so a `write` to a pipe or
  socket whose reader has closed kills the process with signal 13 before `_exit(134)` is reached.
  `SvcStep.sigpipe` models it, after a delivered prefix of the buffer, possibly empty
  (`RunControls.trap_sigpipe_possible`, `trap_sigpipe_prefix_possible`).
- **Blocking.** A blocking write to a full pipe nobody reads never returns; a relation of steps
  represents that as a run that never ends.

So neither the stderr conclusion nor the status conclusion of a trap holds unconditionally. Both
are conditional on the launch premise `StderrReady` (`Concrete/NativeImage/Arm64Run.lean`;
catalogued as `P_stderr_exit` in `Concrete/PremiseCatalog.lean`), a
[writer-applied coordinator default](../decisions.md#decided-2026-12-10-stderr-ready-premise):
every `write(2, buf, count)` at `svc #0` with `count > 0` and all `count` bytes at `buf` readable
returns some `k` with `0 < k ≤ count` and `k ≤ MAX_RW_COUNT`, the first `k` bytes delivered in
order: it never returns `-errno` (`EAGAIN`, `EINTR`, `EPIPE`, `ENOSPC` or any other), never blocks
forever and is not ended by `SIGPIPE`; short writes are admitted, and the loop above delivers the
whole line under every schedule of them, a theorem for both backends
(`Concrete/NativeImage/Arm64WriteAll.lean`). A `write` of `0` bytes, or one whose buffer is not all
readable, is not constrained. The launch assumes this behaviour, and that no signal is sent to the
process from outside it (the machine relation models no externally delivered signal); synchronous
faults the image raises itself, such as `SIGILL` at a UDF word, are steps the premise allows. It is
an environment premise, not a theorem, and no property of the descriptor is claimed sufficient for
it.
Examples of launches that usually satisfy it (examples, not guarantees): fd 2 a terminal, a regular
file on a filesystem with space, or a blocking pipe its reader reads to the end. Examples that
violate it: fd 2 with `O_NONBLOCK` set (a full pipe or socket returns `EAGAIN`), a socket with
`SO_SNDTIMEO` (`EAGAIN` when the timeout expires), `/dev/full` or a full disk (`ENOSPC`), a file at
its `RLIMIT_FSIZE` limit (`SIGXFSZ`, or `EFBIG` when it is ignored), a closed pipe or socket
(`SIGPIPE`, or `EPIPE` when `SIGPIPE` is ignored), a reader that stops reading (the write blocks
forever), and a signal sent to the process. Nothing else in the relation excludes the other outcomes above;
`RunControls` proves, for each committed image, that every execution satisfying the premise
exits with the expected status and streams. Slice 0 adds no `sigaction` call to the entry object.

The qualification launcher runs a compiled image through `child` and `harnessChild`
(nix/QualifyPolicy.lean:10-12, nix/PolicyHarness.lean:8-12), which use `IO.Process.output`: fd 2
is a pipe the harness reads to the end, created without `O_NONBLOCK` (`setup_stdio` in Lean's
`src/runtime/process.cpp` calls `pipe2(fds, O_CLOEXEC)`): one of the examples above that usually
satisfy the premise, an observation of that launcher, not a guarantee and not a theorem. Retrying on `-EINTR` would remove a case Linux never produces
here, at the cost of a sealed edit (below), so it is not recommended.

## Stack alignment

- aarch64-linux: `LinuxEntry.launch_sp` proves `sp % 16 = 0` at entry for every accepted image
  and admissible launch. `bl` does not touch `sp`, so `main` starts with the 16-byte alignment
  AAPCS64 requires, with no adjustment in `_start`. Linux's `start_thread` zeroes every general
  register at entry (arch/arm64/include/asm/processor.h:288-306), so `x29` (frame chain end) and
  `x30` are already 0. `_start` ignores `argc`, `argv`, `envp` and the auxiliary vector: slice-0
  `main` takes no arguments.
- x86_64-linux (second target, same design): `rsp % 16 = 0` at entry; `call main` pushes 8 bytes,
  so `main` sees `rsp ≡ 8 (mod 16)`, which is exactly what the SysV ABI requires at a function
  entry. The stubs are `mov eax, 1; syscall; ret` and `mov eax, 231; syscall; ud2` (the
  arguments are already in `rdi`, `rsi`, `rdx`), and `_start` is
  `call main; mov edi, eax; mov eax, 231; syscall; ud2`. `Syscall.nrWrite`/`nrExitGroup` already
  carry 1 and 231.

## The musl profile

- `Concrete/Native/Policy.lean` (not sealed): a freestanding Linux platform beside the musl one,
  for example `Platform.armLinuxFreestanding (readelf : Tool)`, with no sysroot inputs.
  `Policy.linkInputs` gives it `#["-static", "--build-id=none", "-nostdlib", "-e", "_start"]` and
  the inputs `objects ++ [entry object]`; `Platform.orderedLinkInputs` and
  `Policy.link_orderedInputs` follow. `Policy.assemble` builds the entry object, and
  `Plan.lean` adds one job for it. The checked slice-0 profile selects the freestanding platform;
  `x86Linux`/`armLinux` with `Musl` stay, unchanged, as the development-comparison and hosted
  profiles.
- `nix/native-policy.nix`: the freestanding policy needs only clang, lld and llvm (no `sysroot`),
  so `generate-policy` emits it without the musl root. The musl sysroot stays in `roots` for the
  comparison profile. The `check` derivation qualifies both: the freestanding images on the
  aarch64-linux runner (status, stdout and stderr as today, plus no musl store path in the link
  argv), and the musl images as the comparison.

## Sealed files

The recommended design touches **no sealed file**. Each sealed file that names a libc symbol, and
why it is left unchanged:

| Sealed file | What it pins | Under this design |
|---|---|---|
| `Concrete/Backend/Runtime.lean` | `qbeDiagnostics`/`llvmDiagnostics` call `write`, `_exit`, `abort` (lines 133-155 and 69-127) | unchanged bytes; the entry object defines the three symbols |
| `Concrete/Backend/LLVMIR.lean` | `Global.write/.exit/.abort` render `@write`, `@_exit`, `@abort` (lines 196-198) | unchanged |
| `Concrete/Interfaces/Contracts.lean` | `LCBInput.RuntimeMatches` pins `qbeDiagnostics` (line 2946-2949); the launcher-item lemmas unfold `llvmDiagnostics` (3822-4075, through `LauncherMatches.body_decl_matches_define`) | unchanged |
| `Concrete/Interfaces/Pipeline.lean` | `LCBInput`'s carriers, `runtimeInput` | unchanged: the entry object is a per-target constant, not per-program carrier data |
| `Concrete/Backend/Observation.lean`, `Concrete/Backend/LCBJob.lean` | the body's observation and symbol | unchanged |

Two alternatives would need a reseal; neither is recommended. Each would be one owner-approved
reseal under one ISS-XXXX, with new SHA-256 rows for exactly the listed files in
`scripts/checks/lib/stage_interfaces.sha256`, and any equation lemmas that move pinned in
`scripts/checks/compiler/import_fidelity_reseal.tsv`:

- **Rename the runtime's calls** (`concrete_rt_write`, `concrete_rt_exit`, `concrete_rt_invalid`)
  so no libc name survives: `Runtime.lean` (both renderers), `LLVMIR.lean` (three `Global`
  constructors and their rendering), and `Contracts.lean` (its proofs re-run over the new text;
  `RuntimeMatches`'s statement is unchanged).
- **Retry on `-EINTR`** in the loop: `Runtime.lean` (both renderers) and `Contracts.lean`
  (`LCBInput.runtimeResult` is unchanged, its proofs re-run).

## Obligations this design leaves to the checker

1. The image's `e_entry` holds the `_start` words, and every runtime call to `write`, `_exit` and
   `abort` targets the matching stub (R-0754 done-when (1)).
2. The image has no `PT_INTERP` and no `PT_DYNAMIC` (the ELF reader already refuses both), and no
   run reaches an instruction outside the checked Linux domain (`Arm64Svc.inDomain`: the whole
   system-instruction class but the allow-list's `NOP`, with `svc #0` under its own rule, so no
   `brk`, `hlt`, `svc #imm` with `imm ≠ 0`, hint such as `WFI`, barrier, `MRS`/`MSR` or `DC ZVA`);
   the machine has no step there, so the checker's safety clause refuses such an image.
3. The invalid-word arm is unreachable: obligation O-IW of the
   [decoder plan](final-image-decoder-plan.md), on both backends.
4. The launch premise `StderrReady` above.
