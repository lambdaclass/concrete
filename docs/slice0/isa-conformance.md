# ISA-model conformance, slice-0 hardware increment (R-0746, round 1)

This records what [R-0746](../../ROADMAP.md#r-0746)'s first round qualifies, how, and what stays
open. Tests qualify a premise; they never prove it
([bar decision](../decisions.md#decided-2026-12-09-top-bar), coordinator's proposals).

## The premise

`P_isa_aarch64` (catalog: `Concrete/PremiseCatalog.lean`; statement:
`Concrete/NativeImage/Arm64Fidelity.lean`): an AArch64 processor running a Linux process at EL0
executes each word of the subset (`Arm64Fidelity.inSubset` of the reachable forms of the slice-0
aarch64-linux corpus census) as the checker's machine step `Arm64Svc.Step` does with the vendored
DeepMind model, on `X0`–`X30`, `SP`, `PC`, `NZCV` (`Arm64Fidelity.observe`) and the memory bytes
the instruction reads and writes, from every state where neither faults. It excludes the `svc #0`
and UDF rules (Concrete's process model, R-0754), faults, other registers and other instructions.
No theorem uses the model as a target's machine yet (`nativeReference` registers none).

## What is tested

- **Subset**: the 36 reachable census forms of the four corpus images
  (`tests/golden/native_image/census-aarch64-linux.txt`), derived at run time through the census
  decoder from the images, whose SHA-256 must be the golden's. One corpus word per form is the
  template; the bits whose single flip keeps the form are randomized. Every word of every generated
  image, harness included, must satisfy `inSubset`; a census form without a unit rule fails
  generation, and every form must occur in the generated vectors.
- **Vectors**: one static, no-libc aarch64-linux ELF per vector. The prologue sets `SP`, `NZCV`
  (one random `subs`/`cmp` word of the subset; these are the only flag-setting forms in the
  subset, so the flag states covered are the ones a subset program can reach) and `X0`–`X30`
  (random, a quarter edge values); the block mixes data-processing words, `SP`- and
  `adr`-based loads and stores in the window (unaligned included), forward `b`, `b.cond`, `cbz`,
  `tbz`, calls (`bl`, `ret x30`), balanced `SP` frames and `write(1, …)`; the epilogue writes the
  window and `X0`–`X30`, `SP`, `N`, `Z`, `C`, `V` with one `write`, then `exit_group(status)` or a
  `udf` (`SIGILL`). `PC` is compared through the common exit: both runs must reach the epilogue,
  and the bytes written and the ending must agree.
- **Model side**: the vector's bytes go through the checker's own route (`Elf64.parse`, an
  admissible launch, `Arm64Svc.ofEntry`, `Arm64Run.next` under `.full`); the model's own dump must
  equal its `observe` at the epilogue (harness self-check).
- **Corpus**: the four images run on the processor and in the model; stdout, stderr and wait
  status are compared. Processes run through the exhaustive harness's runner
  (`Exhaustive.Harness.runProcess`), which reads the raw wait status of the zombie, so `trap`'s
  `exit_group(134)` and death by `SIGABRT` differ.
- **Controls** (`local`): the model with `subs`'s carry flipped is reported, as a `C` difference
  only, on the first recorded vector and mismatches every recorded vector; one flipped bit of a
  recorded `X0` is reported as an `x0` difference only.

## Runs and results

| Leg | Where | Oracle | Vectors | Result |
| --- | --- | --- | --- | --- |
| `local` (Tests, gates shard) | any host | committed recording, `tests/golden/native_image/isa-conformance-aarch64-linux.txt`, made under qemu-user 10.2.1 (an emulator, not hardware) | 120 (seeds 1, 2) + 4 images | 0 mismatches; controls pass |
| informational sweep, 2026-12-12 | x86-64 development host | qemu-user 10.2.1 | 3000 (seeds 101–103) + 4 images | 0 mismatches |
| `hardware` mode, local test of the CI path, 2026-12-12 | x86-64 development host | qemu-user 10.2.1 (`--runner`) | 200 (seeds 1, 2) + 200 (fresh seed) + 4 images | 0 mismatches, control caught 100 of 100, 15 s wall |
| `hardware` (CI `ISA conformance (aarch64-linux hardware)`) | `ubuntu-24.04-arm` | the runner's processor | 4000 (seeds 1–4) + 2000 (fresh seed) + 4 images | pending the job's first run |

The CI job prints `uname -a`, the `/proc/cpuinfo` CPU rows, every seed and count, the image
digests and the elapsed time against the commit, and uploads a hardware re-recording of seeds 1
and 2, which replaces the qemu recording once reviewed. Every mismatch is printed with its seed,
vector index and differences; each is a finding (ISS row by the coordinator).

## Upstream's tests for the vendored model

Upstream (google-deepmind/code-verification at `8c8d371f`, `arm64-semantics/Arm64/TESTING.md`)
validates `Arm64/Trusted/` in six layers: kernel-checked encoder/decoder round trips (L1), unit
and conformance suites (L2), lockstep differential tests against LLVM, Unicorn (QEMU TCG) and the
Linux ELF loader (L3), against the Sail Armv9.4-A model (L4), an ASL audit (L5) and case studies
(L6). Its own `Arm64/Testing/README.md` states that real-hardware testing is pending: all its CI
runs on x86-64 against emulators and Sail. No upstream test imports only the six vendored files.

Rerun on 2026-12-12 with Lean 4.35.0 (upstream's pin), the six files taken from
`vendor/deepmind-arm64` and the other upstream modules copied unchanged from the pinned commit:

- L1, `Arm64.Testing.Proofs.EncoderDecoder` (needs 30 unvendored modules through
  `ProofLib.BV.ReflectROBDD`): builds; `encode_of_decode`, `encodeInst_of_decode`,
  `encodeHex_of_decode`, `encodeProg_of_decodeProg` use only `propext`, `Classical.choice`,
  `Quot.sound`.
- L2, `Arm64.Testing.Conformance.IsaConformance` (the whole upstream `Trusted` tree, 51 modules):
  its 13 theorems check.
- L3 Lean side: `diff_eval --dump-suite` gives 226 cases (TESTING.md says 223); after assembling
  the 211 assembly-only cases with the pinned `llvm-mc`/`ld.lld` 21.1.8, `diff_eval --verify`
  decodes and executes all 226 without fault. This compares nothing with another model: the cases
  carry no expected states; Unicorn and Sail produce them at run time.

Not rerun: the L3/L4 comparisons (upstream's Rust runner, Unicorn and Sail sources and their
build dependencies), `unit_tests` and the process, loader and syscall suites (all of ProofLib, the
whole `Trusted` tree, ELF fixtures absent from the commit, `qemu-aarch64`), and L5 (a manual
audit). Upstream's recorded snapshots (`ElfLoaderDiff`, `ProcessE2E`) come from
`qemu-aarch64` 10.0.13 and concern the loader and process layers, not the six files.

## Open

- The x86 host's run: no Lean x86-64 model exists; the coordinator proposed that it wait for the
  x86_64-linux target, and the owner has not ruled
  ([record](../decisions.md#decided-2026-12-10-libc-target)); until the owner does, it stays part
  of this increment.
- aarch64-macos, with that target (R-0505); the Mac mini run belongs to it.
- LCB's own ISA model (R-0505).
- Comparison with the vendor's machine-readable specification (ASL, or Sail as upstream does).
- The first hardware result and the hardware recording (the CI job above).
