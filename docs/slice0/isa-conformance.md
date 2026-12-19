# ISA-model conformance, slice-0 hardware increment (R-0746)

This records what [R-0746](../../ROADMAP.md#r-0746)'s slice-0 increment qualifies, how, and what
stays open. Tests qualify a premise; they never prove it
([bar decision](../decisions.md#decided-2026-12-09-top-bar), coordinator's proposals).

## The premise

The aarch64 ISA-fidelity premise (catalog: `Concrete/PremiseCatalog.lean`; statement:
`Concrete/NativeImage/Arm64Fidelity.lean`): an AArch64 processor running a Linux process at EL0
executes each word of the subset (`Arm64Fidelity.inSubset` of the reachable forms of the slice-0
aarch64-linux corpus census) as the `inst` rule of the checker's machine step `Arm64Svc.Step` does
with the vendored DeepMind model (`Arm64.decode` gives an instruction in the checked domain, then
`Arm64.execInstWithSvc Arm64.noSyscalls`), on `X0`–`X30`, `SP`, `PC`, `NZCV`
(`Arm64Fidelity.observe`) and the memory bytes the instruction reads and writes, from every state
where the processor does not fault.

`inSubset` is decided by encoding fields alone: the census classifier (`Census.AArch64.classify`,
census tooling, not the vendored decoder) names the form, and `Arm64Fidelity.allocated` refuses the
reserved and unallocated encodings of the vetted classes (Arm DDI 0487, C4.1). Both live in
`Concrete/NativeImage/Arm64Fidelity/Subset.lean`, and the generator in
`ConcreteChecks/NativeImage/IsaGenerator.lean`; neither has a module of the vendored model in its
import closure, so neither can ask the vendored decoder: a call to `Arm64.decode` there does not
elaborate, and adding the import it needs fails the import fidelity gate
(`scripts/checks/compiler/import_fidelity.sh`, mode `isolated`, over the rows of
`import_fidelity_isolated.tsv`, read from the `.olean` import graph). A word the vendored decoder
refuses is a disagreement the tests report, not a word outside the subset.

The premise excludes:
- the `exception` and `udf` classes, so the `svc #0` and UDF rules of `Arm64Svc.Step` (Concrete's
  process model, R-0754);
- logical immediates with a non-canonical rotation (`Arm64Fidelity.nonCanonicalRotation`), a
  recorded disagreement (finding below);
- classes `allocated` does not vet, faults, other registers and other state.

`nativeReference` registers the aarch64-linux machine (`Arm64ProcessLink.machine`, whose steps are
`Arm64Process.step` over `Arm64Svc.Step`), so the aarch64 ISA-fidelity premise is the ISA half of
the catalog's machine-model premise for that target. The tests qualify that half; they prove
neither. The trusted-base table in `docs/compiler/STAGE_INTERFACES.md` gives both premises' ids
and statuses.

## What is tested

- **Subset**: the reachable census forms of the four corpus images
  (`tests/golden/native_image/census-aarch64-linux.txt`), derived at run time through the census
  classifier from the images, whose SHA-256 must be the golden's: 36 forms, 34 in the premise's
  subset plus the process-model `svc #0` and `udf` forms. Every reachable corpus word must be in
  the subset or a process-model word (else the run is refused). One corpus word per form is the
  template; the bits whose single flip keeps the form are randomized, and a candidate is kept if
  its encoding fields keep it in the subset. Every word of every generated image, harness
  included, must be in the subset or a process-model word; a census form without a unit rule
  fails generation.
- **Coverage**: counted on the block words the model executes before the epilogue, not on emitted
  words (setup, teardown and skipped words do not count), and only on vectors whose run agrees with
  the processor's. Every one of the 34 subset forms must be executed by some agreeing vector's
  block: in `local`, among the recorded vectors (each seed's recorded vectors are exactly those it
  generates at its declared count), and in `hardware`, among the vectors run.
- **Vectors**: one static, no-libc aarch64-linux ELF per vector. The prologue sets `SP`, `NZCV`
  (one random `subs`/`cmp` word of the subset; these are the only flag-setting forms in the
  subset, so the flag states covered are the ones a subset program can reach) and `X0`–`X30`
  (random, a quarter edge values); the block mixes data-processing words, `SP`- and
  `adr`-based loads and stores in the window (unaligned included), forward `b`, `b.cond`, `cbz`,
  `tbz`, calls (`bl`, `ret x30`), balanced `SP` frames and `write(1, …)`; the epilogue writes the
  window and `X0`–`X30`, `SP`, `N`, `Z`, `C`, `V` with one `write`, then `exit_group(status)` or a
  `udf` (`SIGILL`). `PC` is not in the dump and is not compared as a value: the model's run must
  reach the epilogue's address (an epilogue-reachability check), and its state there is compared
  with the processor's dump, which the epilogue writes (a final-state comparison); the bytes
  written and the ending must agree. A wrong branch inside the block that reconverges before the
  epilogue with the same final state is not detected.
- **Model side**: the vector's bytes go through the checker's own route (`Elf64.parse`, an
  admissible launch, `Arm64Svc.ofEntry`, `Arm64Run.next` under `.full`, which is defined as
  `Arm64Run.nextWith Arm64.decode`; the planted decoder bug runs `nextWith` with its decoder); the model's own dump must
  equal its `observe` at the epilogue (harness self-check). A model that has no step for a
  generated word, or does not reach the epilogue, is a mismatch.
- **Corpus**: the four images run on the processor and in the model; stdout, stderr and wait
  status are compared (`compareImage`; vectors use `compareVector`). Processes run through the
  exhaustive harness's runner (`Exhaustive.Harness.runProcess`), which reads the raw wait status
  of the zombie, so `trap`'s `exit_group(134)` and death by `SIGABRT` differ.
- **Controls** (`local` on every recorded vector; `hardware` on the first 100 vectors of the first
  fixed seed):
  - the model with `subs`'s carry flipped must mismatch at least one vector; on the first recorded
    vector it is reported as a `C` difference only (120 of 120 recorded vectors on the committed
    recording);
  - a decoder bug planted in the model's decoder (`Mutation.refuseRotatedLogicalImm`,
    `Mutation.decode`: it refuses every logical immediate with `immr ≠ 0`, a legal encoding of the
    subset) must be reported on exactly the vectors whose block executes such a word, only as a
    stuck model, and on at least one (31 of 120 on the committed recording). Generation cannot consult a
    decoder (above), and the generator takes no admission rule as a parameter. Among the generator's
    vectors for the recorded seeds and counts, those a generator filtering through the bugged
    decoder could emit (`decoderFiltered`: every subset word decoded) must each run in the bugged
    model as in the unmutated one, so under such a generator the bug is never reported; the filter
    must drop and keep at least one vector (86 of 120 kept on the committed recording). Restoring a
    direct `Arm64.decode` call in `Form.random` (Codex's round-2 experiment, round 1's code) is
    refused structurally, not by this control: the import fidelity gate's `isolation-plant` and
    `isolation-plant-import` controls plant exactly that call into a copy of the generator;
  - one flipped bit of a recorded `X0` is reported as an `x0` difference only;
  - hostile edits of the recording, each refused with its own message (list below);
  - the exclusion probe: the vendored decoder still refuses the legal non-canonical rotation
    `0x1202f000`; when it accepts it, the probe fails and the exclusion is to be dropped.

## Recordings

A recording (`ConcreteChecks.NativeImage.IsaConformance.Recording`) has exactly one accepted
layout: header rows (`# ` comments and at least one `host ` row), then per seed a
`seed S count N` row followed by vectors `vec-S-0` .. `vec-S-(N-1)` in order, then the four
corpus images in their fixed order; each image is an `elf NAME SHA256` row followed by its
`run NAME ENDING STDOUT STDERR` row. `Recording.parse` refuses, with a message, never by skipping:
an unknown, stray, duplicated or misplaced row; a seed declared twice or not below `2^64`; a count
of 0 or above 1000000; a number not in canonical decimal (sign, separator, leading zero, non-digit);
a digest that is not 64 lowercase hexadecimal digits; a byte field other than `-` or nonempty
lowercase hexadecimal of even length; an ending other than an exit status below 256 or `signalN`
with N in 1..64 (a timed-out or missing run is no observation); two rows recording the same image
bytes; a missing final newline; and any text that is not the rendering of what it parses to.
Replay then requires every recorded vector's digest to be that of the image its seed and index
generate, so the recorded vector set is exactly the set the declared seeds generate (count and
identity). The `local` controls check the refusal of: the second seed's row renamed to the first
seed, a count `BOGUS`, a seed with a leading zero, a count lowered or raised by one, a run row
duplicated at the end, an empty or uppercase stdout field, a `timeout` ending, exit status 256, an
unknown row after the header, and no final newline. These edits, and Codex's round-2 coverage
probe (seed 1 cut to two vectors and seed 2 to six, the `seed` rows declaring those counts; it
parses and agrees, and replay refuses it because no block executes `b.cond o1=0 o0=0`, `adr op=1`
or `tbz op=0`), are applied to the committed recording, a fixed fixture, whatever recording
`local` replays: a valid one-seed recording replays (60 vectors, all 34 forms covered).

What a recording can still do: it is the processor's word. A recording made on another machine,
or edited consistently (a different run row that still parses), is accepted if the model agrees
with it; the `host` rows are not authenticated. The CI job's own run, compared on the processor in
the same job, is the hardware evidence; the committed recording lets every host replay it.

`record` and `hardware` take a schedule `SEED... --count N` (and `--fresh M` for `hardware`): at
least one seed, distinct, canonical decimal, below `2^64`; counts in 1..1000000; each option once,
tracked by name whatever its value (`--count 0 --count 60` is refused). Anything else is refused.
`hardware --out` writes its runs only when `Recording.parse` accepts them (a timed-out run has no
row in the format, so then no file is written and the run is reported as a mismatch). A written
file is a parseable recording, not one `local` is bound to accept: replay still requires zero
mismatches, coverage and the controls. An option followed by another option (`--runner --out`)
is refused; `local` checks the schedule parser's refusals (`scheduleControls`).

## Runs and results

| Leg | Commit | Where | Oracle | Vectors | Result |
| --- | --- | --- | --- | --- | --- |
| `hardware` (CI `ISA conformance (aarch64-linux hardware)`, run 48983222860) | `c200502c` | `ubuntu-24.04-arm`, Linux 7.0.0-1020-azure aarch64; CPU implementer 0x41, part 0xd49 (Arm Neoverse-N2), variant 0x0, revision 0 | the runner's processor | 4000 (seeds 1–4) + 2000 (fresh seed 1162643511) + 4 images | 0 mismatches, `subs` control 100 of 100, 263 s |
| `hardware` (CI, run 48989474690) | `70b2d6a6` (round 2) | the same runner type and processor (implementer 0x41, part 0xd49) | the runner's processor | 4000 (seeds 1–4) + 2000 (fresh seed 4343518221875618534) + 4 images | 0 mismatches, all 34 forms covered, `subs` control 100 of 100, decoder-bug control 24 of 100, 295 s |
| `hardware` (CI, run 48997015833) | `aebe697c` (round 3) | the same runner type and processor (implementer 0x41, part 0xd49, Linux 7.0.0-1020-azure) | the runner's processor | 4000 (seeds 1–4) + 2000 (fresh seed 2143460530617304262) + 4 images | 0 mismatches, all 34 forms covered, `subs` control 100 of 100, decoder-bug control 24 of 100, 296 s |
| `local` (Tests, gates shard; here run on the development host) | `b4a573da` (round 3) | x86-64 development host | committed recording (run 48983222860's processor recording) | 120 (seeds 1, 2) + 4 images | 0 mismatches; all 34 forms exercised by agreeing recorded vectors; `subs` 120 of 120; decoder bug 31 of 120; decoder-admitting generator: bug unreported on 120 of 120; 12 parser refusals and Codex's coverage probe refused |
| `local` replay of run 48989474690's `--out` file | `7652af5e` (round 3) | x86-64 development host | that run's processor runs | 6000 + 4 images | exit 0: 0 mismatches; all 34 forms exercised by agreeing vectors; `subs` 6000 of 6000; decoder bug 1116 of 6000; decoder-admitting generator: bug unreported on 6000 of 6000 |
| `local` (committed recording) | `6c493db0` (round 4) | x86-64 development host | committed recording (run 48983222860's processor recording) | 120 (seeds 1, 2) + 4 images | exit 0: 0 mismatches; all 34 forms covered; `subs` 120 of 120; decoder bug 31 of 120; decoder-filtering generator keeps 86 of 120, bug unreported on each; 12 recording refusals, 7 schedule refusals; Codex's coverage probe refused (also as a file passed to `local`: exit 1, `b.cond o1=0 o0=0`, `adr op=1`, `tbz op=0` uncovered) |
| `local` replay of run 48997015833's `--out` file | `6c493db0` (round 4) | x86-64 development host | that run's processor runs (round 3's harness) | 6000 + 4 images | exit 0: 0 mismatches; all 34 forms covered; `subs` 6000 of 6000; decoder bug 1115 of 6000; decoder-filtering generator keeps 4765 of 6000, bug unreported on each |
| `hardware` (CI on main, run 49045356805, job 150861308400) | `3842900e` (round 4 as landed, #350) | `ubuntu-24.04-arm`, Linux 7.0.0-1020-azure aarch64; CPU implementer 0x41, part 0xd49 (Arm Neoverse-N2), variant 0x0, revision 0 | the runner's processor | 4000 (seeds 1–4) + 2000 (fresh seed 14750678477304052555) + 4 images | 0 mismatches, all 34 forms covered, `subs` control 100 of 100, decoder-bug control 24 of 100, 290 s |
| `hardware` (CI on main, run 49637183153) | `ee25a67e` | the same runner type, kernel version and processor | the runner's processor | 4000 (seeds 1–4) + 2000 (fresh seed 8775124724142577630) + 4 images | the same counts, 293 s |
| `hardware` (CI on main, run 49777470132) | `d4b7adde` | the same | the runner's processor | 4000 (seeds 1–4) + 2000 (fresh seed 16705162214613495762) + 4 images | the same counts, 281 s |
| `hardware` (CI on main, run 49806537067) | `d9bbc55d` | the same | the runner's processor | 4000 (seeds 1–4) + 2000 (fresh seed 8177799659557960918) + 4 images | the same counts, 292 s |
| `hardware` (CI merge group of #375, run 50380439847, job 155431394874, success) | `58bff04f4` (the merge group's head, which landed as main) | `ubuntu-24.04-arm`, Linux 7.0.0-1020-azure aarch64; CPU implementer 0x41, part 0xd49 (Arm Neoverse-N2), variant 0x0, revision 0 | the runner's processor | 4000 (seeds 1–4) + 2000 (fresh seed 11171676186143571170) + 4 images | 0 mismatches, all 34 forms covered, `subs` control 100 of 100, decoder-bug control 24 of 100, 285 s |
| `hardware` mode, local test of the CI path, 2026-12-12 | round-2 working tree, before `604813c8` | x86-64 development host | qemu-user 10.2.1 (`--runner`) | 80 (seeds 1, 2) + 20 (fresh) + 4 images, `--out` replayed by `local` | 0 mismatches; controls pass |

Run 48989474690 ran round 2's harness on the processor. Round 3 (`7652af5e`, `b4a573da`) changes the
decoder-bug control (planted in the model's decoder, with the decoder-admission check) and counts
coverage on agreeing vectors only; the generator's vectors are unchanged (the committed recording
replays digest for digest), and the replay of run 48989474690's 6000 processor runs above exercises
round 3's rules on processor data. Round 3's `hardware` mode ran on the processor in run
48997015833. The round-1 qemu recording and the processor's agree byte for byte on all 120 vectors and
4 images (only the header rows differ). Round 4 (`6c493db0`, `0562e985`) moves the generator and the encoding-field subset into modules
without the vendored model and removes the generator's admission parameter; the generated vectors
are unchanged (both recordings above replay digest for digest), and `0562e985` changes a comment
of the check driver and repairs the import fidelity gate, which fails at `6c493db0`: the plant
controls' admission line (`admit` renamed `admission`) and the stale-row check (a row must name a
built `.olean`).

Round 4's harness ran on the processor in the CI job on main: first in run 49045356805, on the
commit that landed it, and the table lists three later runs. Between `0562e985` and `3842900e` the only
harness change is the wording of one comment and one message of the check driver. Since then, up to
`d9bbc55d`, the model-side module `IsaConformance.lean` changed only where it takes the launch witness
from (`LaunchWitness.armLaunch`), and the generator did not change. The four runs' logs name the same four
corpus-image digests. The numbers are from each run's `isa-conformance-aarch64-linux` artifact, which
GitHub keeps for 90 days. These runs are on GitHub's hosted aarch64 runner; none is on the Mac mini.

**The latest run, and its reuse for `553c972e9`.** The job `ISA conformance (aarch64-linux hardware)` of
CI run 50380439847 (event `merge_group`, the merge queue of #375) ran at `58bff04f41546b830a7ddd7d074121abeb406e99`,
the commit main then took. Its result is `success`; the numbers in the table are from that job's log, which
names the same four corpus-image digests as run 49806537067's. This record is written against main at
`553c972e9`; #376 and #377 landed between the two. `git diff --stat 58bff04f4
553c972e9` lists seven files: `.github/workflows/slice0-exhaustive.yml`, `ISSUES.tsv`, `ROADMAP.md`,
`changelog.d/2026-12-19-slice0-wrong-compiler-5.md`, `docs/slice0/WRONG_COMPILER.md`,
`scripts/checks/compiler/wrong_compiler.lean` and `scripts/checks/lib/slice0_common.sh`. The job builds
`scripts/checks/compiler/isa_conformance.lean` with `isa_conformance.toml` against the workspace's Lean
libraries and reads the committed corpus images; `lean_action_ci.yml`, which defines the job, did not change.
None of the seven files is a module of a Lean library, the harness, its lakefile, a corpus image or that
workflow: `wrong_compiler.lean` is a script run by `lean --run`, outside every `lean_lib`, and the shell
library is read by `tests.sh`, not by this job. So the run stands for `553c972e9` too. A later change to
the model, the generator, the harness or the corpus needs a new run.

**Pending, an owner question:** the Mac mini run. No run in this table is on the Mac mini, and the owner has
not ruled whether that run moves to the aarch64-macos target ([open](#open)).

The CI job prints the commit, `uname -a`, the `/proc/cpuinfo` CPU rows, every seed and count, the
image digests and the elapsed time, and uploads the log, every run with each image's SHA-256
(`isa-conformance-run.txt`, a recording `local` replays) and a re-recording of seeds 1 and 2.
Every mismatch is printed with its seed, vector index and differences; each is a finding (ISS row
by the coordinator).

## Finding: non-canonical logical-immediate rotations

The vendored decoder (`Arm64.decodeBitMasksValid`, `vendor/deepmind-arm64/Arm64/Trusted/ISA/Decode.lean`)
refuses a logical immediate whose `immr` has a bit at or above the element size set. The
architecture's `DecodeBitMasks` reads `immr AND levels` and leaves such a word defined (for
example `0x1202f000`, `and w0, w0, #0x55555555` with `immr = 2`). Round 1's generator asked the
decoder whether to admit a word, so it never generated one; with the subset decided by encoding
fields the disagreement is visible. It is excluded from the premise by name
(`nonCanonicalRotation`) and pinned by the exclusion probe. No reachable word of the slice-0 corpus
uses such an encoding (`subsetOf` refuses the corpus otherwise; assemblers emit the canonical
rotation); that is checked for the corpus only. A compiler-emitted word outside the corpus that
used one would not be trusted silently: the model has no step for it, so the image checker fails
closed. Not yet confirmed on the processor: a vector
holding such a word is not generated, because the exclusion keeps it out of the subset. Proposed
ISS row (coordinator to allocate): vendored decoder refuses architecturally defined non-canonical
logical-immediate rotations.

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

- The x86 host's run: no Lean x86-64 model exists. It comes after slice 0
  ([owner, 2026-12-14](../decisions.md#decided-2026-12-14-x86-hardware-after-slice0)).
- aarch64-macos, with that target (R-0505). This record places the Mac mini run there; the owner has not
  ruled on that placement, so until the owner does, the run stays part of slice 0's increment
  ([same record](../decisions.md#decided-2026-12-14-x86-hardware-after-slice0)).
- LCB's own ISA model (R-0505).
- Comparison with the vendor's machine-readable specification (ASL, or Sail as upstream does).
- Confirming the non-canonical rotation finding on the processor (a dedicated probe image).
