# Slice-0 native fixture images (R-0754)

The eight images here are the inputs of the M1 opcode census and of the ELF64 reader controls
([ROADMAP R-0754](../../../ROADMAP.md#r-0754)). `scripts/checks/compiler/native_image_census.lean`
checks `census-<target>.txt` and `ConcreteChecks/NativeImage/Fixtures.lean` (each image whole, as
`LEBytes`) against them. The kernel-checked reader, fetch and entry-state controls in
`ConcreteChecks/NativeImage/` read the images through that file. Each census golden records
every image's SHA-256, program headers, `AT_PHDR` and `PT_TLS`, per-form instruction counts of
the swept and of the reachable code, the reachable indirect transfers and the system call number at
each reachable `syscall`/`svc` (or `unknown`).

| File | Program | Route | Backend |
| --- | --- | --- | --- |
| `<target>/answer-lcb.exe`, `<target>/answer-llvm.exe` | `tests/slice0/answer.con` (exit 42) | checked | LCB, LLVM |
| `<target>/trap-lcb.exe`, `<target>/trap-llvm.exe` | `tests/slice0/trap.con` (overflow trap, exit 134) | unchecked | LCB, LLVM |

These are the two programs and routes the Nix package's fixtures output builds
(`nix/EmitPolicyFixtures.lean`, called from `nix/BuildPackage.lean`).

## How they were built (2026-12-09, tree `5fb6bbee6`)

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

- Host target: the census check rebuilds the four images of the host's target from
  `tests/slice0/` through the build route (`Driver.loadRun` at the production profile, then
  `Native.llvmPlan`/`Native.lcbPlan` run by `Native.runAccepted` under `CONCRETE_NATIVE_POLICY`)
  and requires them byte-identical to the files here; `--update` rewrites them. On an x86-64 host
  this covers `x86_64-linux/`.
- Each Linux system's own native build: the Nix package check (`nix/QualifyPolicy.lean`, run by
  `nix flake check` and the `nix-package` CI job on each system) requires the images its first
  build directory links from the package's fixtures to equal `tests/golden/native_image/<system>/`
  byte for byte (`nix/native-policy.nix` passes the directory). On aarch64-linux this compares the
  cross-linked aarch64 images with the native aarch64 toolchain's output.
- `llvm-objdump` (LLVM 21, `$CONCRETE_SLICE0_LLVM`) cross-checks the census decoders on every
  image: inside the executable sections, the same instruction boundaries and lengths and the same
  undecoded words; outside them, no reachable census instruction; and one instruction per census
  form (on AArch64, an alias counts as the instructions it is an alias of). It runs as a
  subprocess of the test only.
