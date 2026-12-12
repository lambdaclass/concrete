# Slice-0 native fixture images (R-0754)

The eight images here are the inputs of the M1 opcode census and of the ELF64 reader controls
([ROADMAP R-0754](../../../ROADMAP.md#r-0754)). `scripts/checks/compiler/native_image_census.lean`
checks `census-<target>.txt` and `ConcreteChecks/NativeImage/Fixtures.lean` (each image whole, as
`LEBytes`) against them. The kernel-checked reader, fetch and entry-state controls in
`ConcreteChecks/NativeImage/` read the images through that file. Each census golden records
every image's SHA-256, program headers, `AT_PHDR` and `PT_TLS`, per-form instruction counts of
the swept and of the reachable code, the reachable indirect transfers and the system call number at
each reachable `syscall`/`svc` (or `unknown`). The aarch64-linux golden also records, per form, how
the checker's machine (`Concrete.NativeImage.Arm64Svc.Step`) treats its words: how many the
vendored DeepMind decoder (`Arm64.decode`) decodes and refuses, swept and reachable, as the decoder
answers (it refuses `udf #0` and accepts `udf #imm` for `imm ≠ 0`), how many reachable ones decode
to an instruction outside the checked Linux domain (`Arm64Svc.inDomain`: the whole
system-instruction class, such as `brk`, `WFI`, `DMB`, `MRS` or `DC ZVA`, but the allow-list's
`NOP`; `svc #0` has its own rule), and, separately, how many reachable words are UDF words
(`0x0000xxxx`), where the machine's step is `SIGILL` whatever the decoder answers. The check fails
if a reachable word of any form but `udf` is in no step rule's word class (`MachineWord.steps`:
refused by the decoder, or outside the domain and not `svc #0`; a classification of the word, not
a machine step evaluated at a state), if a `udf` word is not a UDF word, or if a word of another form is.

| File | Program | Route | Backend |
| --- | --- | --- | --- |
| `<target>/answer-lcb.exe`, `<target>/answer-llvm.exe` | `tests/slice0/answer.con` (exit 42) | checked | LCB, LLVM |
| `<target>/trap-lcb.exe`, `<target>/trap-llvm.exe` | `tests/slice0/trap.con` (overflow trap, exit 134) | unchecked | LCB, LLVM |

These are the two programs and routes the Nix package's fixtures output builds
(`nix/EmitPolicyFixtures.lean`, called from `nix/BuildPackage.lean`).

The `aarch64-linux/` images are **freestanding** (round 6, owner decision 2026-12-10,
`docs/decisions.md#decided-2026-12-10-libc-target`): no libc, linked `-static --build-id=none
-nostdlib -e _start` from the backend's objects and the entry object (`Concrete/Native/Entry.lean`:
`_start`, `write`, `_exit`, `abort` as bare system-call stubs; `NativePolicy.Platform.armLinuxFreestanding`).
The `x86_64-linux/` images stay statically linked against musl until that target's round.

## aarch64-linux: how they were built (2026-12-10, round 6)

`scripts/checks/compiler/native_image_census.lean --update` on an x86-64 Linux host, through the
real driver (`Driver.loadRun` at the production profile, `Native.llvmPlan`/`Native.lcbPlan`, run by
`Native.runAccepted`) under the aarch64-linux freestanding policy built from that host's pinned LLVM
(`CONCRETE_NATIVE_POLICY_AARCH64_LINUX`, `nix/native-policy.nix`'s `aarch64FreestandingPolicy`).
The native aarch64-linux policy differs only in its tool paths (clang, lld and llvm 21.1.8 built for
aarch64); the Nix package check on that system requires its build to equal these files byte for byte.

Checks made when they were committed: all four ran under `qemu-aarch64` (qemu-user 11.1.2) on the
x86-64 host. `answer` exits 42 with empty streams; `trap` writes
`concrete: trap: overflow at tests/slice0/trap.con:4:14 (site 2)` and a newline to stderr and exits
134. The Nix package check runs them natively on the `ubuntu-24.04-arm` CI runner and compares each with its
static-musl build (below).

## x86_64-linux, and the aarch64-linux images before round 6: how they were built (2026-12-09, tree `5fb6bbee6`)

1. Backend outputs: `lake env lean --run nix/EmitPolicyFixtures.lean <target> tests/slice0/answer.con
   tests/slice0/trap.con <dir>` for `x86_64-linux` and `aarch64-linux`, on an x86-64 Linux host.
   The aarch64 outputs are byte-identical to the coordinator's copy of the native aarch64-linux
   package's fixtures output (`concrete-coord/nocompiler/a64fix/first`).
2. Each backend's plan jobs (`Concrete/Native/Plan.lean`, `Concrete/Native/Policy.lean`), with the
   exact argv and environment the runner uses: `clang --no-default-config --target=<triple>
   -fintegrated-as -nostdinc -c -O0 -g0 -w -fdebug-compilation-dir=. -x assembler|ir`, then
   `ld.lld -static --build-id=none crt1.o crti.o <objects> libc.a crtn.o`, under `LC_ALL=C TZ=UTC
   SOURCE_DATE_EPOCH=1 ZERO_AR_DATE=1 TMPDIR=.`. Tools: the pinned `clang-21.1.8` and `lld-21.1.8`
   from `flake.lock`'s nixpkgs (x86-64 host builds). Link inputs: that nixpkgs' `pkgsStatic.musl`
   1.2.5 for each target, `/nix/store/05c4skaigahk0yj3z1graj7837c7qm10-musl-static-x86_64-unknown-linux-musl-1.2.5`
   and `/nix/store/d6p0wx0p6c9bvhdagzalkz986a1f6x0m-musl-static-aarch64-unknown-linux-musl-1.2.5`
   (the latter substituted from cache.nixos.org, the path the native aarch64 policy pins).

Checks made when the images were committed:

- x86-64: `concrete build tests/slice0/answer.con` through the real CLI and runner produced
  `lcb.exe` and `llvm.exe` byte-identical to the replayed jobs' `answer` images, so the replay
  reproduces the runner. (The CLI builds only the checked route, which refuses `trap.con`.)
- Every image ran: `answer` exits 42 with empty streams; `trap` writes
  `concrete: trap: overflow at tests/slice0/trap.con:4:14 (site 2)` and exits 134. The aarch64
  images ran under `qemu-aarch64` (qemu-user 11.1.2).
- The x86-64 census's instruction boundaries equal `llvm-objdump -d` (21.1.8) on all four images,
  apart from objdump printing each `lock` prefix on its own line (5 per image). The aarch64 class
  totals agree with objdump's mnemonic counts (for example `answer-lcb`: 29 `bl`, 42 `b`, 18
  `svc`, 4 `brk`, 28 `nop`, 6 `mrs`, 3 `dmb`, 2 `udf`).

## How they are kept current (round 2)

- Fresh builds: the census check rebuilds images from `tests/slice0/` through the build route
  (`Driver.loadRun` at the production profile, then `Native.llvmPlan`/`Native.lcbPlan` run by
  `Native.runAccepted`) and requires them byte-identical to the files here; `--update` rewrites
  them. On an x86-64 Linux host it rebuilds `x86_64-linux/` under `CONCRETE_NATIVE_POLICY`, and on
  every Linux host it rebuilds `aarch64-linux/` under the freestanding policy
  `CONCRETE_NATIVE_POLICY_AARCH64_LINUX`.
- Each Linux system's own native build: the Nix package check (`nix/QualifyPolicy.lean`, run by
  `nix flake check` and the `nix-package` CI job on each system) requires the images its first
  build directory links from the package's fixtures to equal `tests/golden/native_image/<system>/`
  byte for byte (`nix/native-policy.nix` passes the directory). On aarch64-linux this compares the
  cross-linked aarch64 images with the native aarch64 toolchain's output. There, the check also
  re-assembles the entry text with the policy's assembler and requires the pinned entry object's
  bytes. It builds each image again with the static-musl comparison policy, from the same object
  bytes, and requires both builds to exit with the same status and write the same stdout and stderr
  (`compareWithMusl`).
- `llvm-objdump` (LLVM 21, `$CONCRETE_SLICE0_LLVM`) cross-checks the census decoders on every
  image: inside the executable sections, the same instruction boundaries and lengths and the same
  undecoded words; outside them, no reachable census instruction; and one instruction per census
  form (on AArch64, an alias counts as the instructions it is an alias of). It runs as a
  subprocess of the test only.

## ISA conformance recording (R-0746)

`isa-conformance-aarch64-linux.txt` holds recorded runs that `scripts/checks/compiler/isa_conformance.lean
local` replays against the model: the SHA-256 and the processor's stdout, stderr and ending of
vectors 0–59 of seeds 1 and 2 and of the four images above. Its `host` rows say what ran them. The
committed file was recorded under qemu-user 10.2.1 on an x86-64 host (an emulator, not hardware);
the `ISA conformance (aarch64-linux hardware)` CI job uploads a recording of the same vectors made
on an aarch64-linux processor, which replaces it once reviewed. A generator change that alters a
vector's image makes the replay fail until the file is recorded again (`record`).
