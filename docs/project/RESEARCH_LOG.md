# Research log

This is the home for research digests. Each entry records the external paper or tool we
considered, what it shows, our verdict (ADOPT, STUDY or REJECT) and why, and any roadmap row
it changed. The roadmap cites a paper only when a row's design depends on it.

## 2026-12-09 final-image checker

- **ADOPT (copy selected parts) — [NoCompiler](https://github.com/h5i-dev/NoCompiler) v0.1.5 (Apache-2.0, Lean 4.35.0, the toolchain Concrete pins).**
  A typed-assembly framework whose Lean checkers prove memory safety and functional equivalence
  of machine code for RV64 and AArch64, with experimental Thumb-2 (Armv7E-M) support: a typed
  memory-safety checker and an equivalence that compares finished runs at the ABI level. What its
  proofs give, as its source states them:
  - The AArch64 function checker's soundness theorem (`Fn.check_soundIn`) gives safe execution
    that meets the function's signature and terminates, only for signatures not marked
    `partial` and under the entry, precondition, mapping (`Mapped`), protection (`Protected`)
    and callee-contract hypotheses. For a `partial` signature it gives no termination
    (`Fn.check_soundP`).
  - The ELF binding proves, for the restricted static ELF64 images its program-header reader
    accepts, that the checked code words are the bytes its modeled Linux loader maps executable
    (`LinuxA64.loaded`). It is a proof about that supported image path under modeled loading,
    not about the kernel's loader.
  - Its documentation states that kernel-only mode (`--kernel-only`) accepts only `propext`,
    `Classical.choice` and `Quot.sound`, and that the default native mode uses `native_decide`
    and `bv_decide` and trusts Lean's compiler and runtime. Our equivalence run below reported
    native mode although `--kernel-only` was passed.
  - Its equivalence is function-level. `PartialEquiv` relates finished runs of two functions and
    says nothing about runs that do not finish; total equivalence adds termination and safety
    from the typed checker. On AArch64 the observation has no system-call trace, and `svc` and
    calls out of the image are rejected. Whole-program replacement needs two images identical
    outside the replaced regions, with the same layout.
  - For Lean-proved results, the Rust components only propose certificates that a Lean checker,
    proved sound, re-checks. Rust-only "checker-accepted" verdicts trust the Rust code, and so do
    the whole-binary image scans that a replacement proof keeps as `checked-by-tool` hypotheses
    unless `--kernel-scans` is given.
  - ISA semantics are tested, not proved. RV64 is tested against QEMU and Sail. The vendored
    DeepMind AArch64 model rests on upstream's differential tests (LLVM, Unicorn, Sail), and
    NoCompiler's small AArch64 extension layer and its Thumb-2 model are tested against QEMU and
    LLVM.
  - It has no Lean x86-64 ISA model; its untrusted `analyze` toolkit decodes x86-64, but nothing
    it computes enters a proof. Its AArch64 Linux system-call contract admits `read`, `write`,
    `exit` and `exit_group`, records neither delivered bytes nor file descriptors, and lets the
    process exit with any status. Its RV64 model does record a trace of reads, writes and exit.

  We first built it from source on a CI server in an exploratory run whose log is not archived,
  so we report no build timings; the timings below come from the hands-on run. R-0754 plans to
  copy the fitting parts (the DeepMind AArch64 model if the first target is aarch64-linux, the
  ELF reader and its binding
  proof, the system-call contract's interface, reusable execution lemmas and, for the body part
  of the LLVM transfer, the AArch64 relational checker) under the licence and trust-ban
  conditions it lists, and to keep Concrete's own target reference, process-effect model,
  source claim and certificate format. Reusing the
  AArch64 model is the reason aarch64-linux is proposed as the first checked target; the owner
  has not decided the first target.
- **Hands-on with Concrete output (2026-12-09).** The coordinator ran NoCompiler v0.1.5 (commit
  `3b788e97279253f0fe925c74255aa281d9b0831c`) on the CI server concrete-ci-2. The inputs, the
  equivalence result files, the exact commands and the Concrete commit and build command that
  produced the inputs are archived in
  [`research/2026-12-09-nocompiler/`](research/2026-12-09-nocompiler/README.md). Scope: the
  assembly text of the `concrete_body` function that Concrete's package build emits for the
  slice-0 programs `answer.con` and `trap.con` on aarch64-linux (LCB backend), with internal labels
  renamed to `.L` locals, instructions unchanged, and a NoCompiler signature (`out x0: int`, not
  `partial`) prepended. These were function bodies, not linked images, so no ELF binding, start-up
  code, runtime or trap rendering was checked.
  - Typed safety: `safe prove --kernel-only` of the `answer.con` body proved in 2.1 s with only
    `propext`, `Classical.choice` and `Quot.sound` (the coordinator's record of the run; its output
    was not saved as a file). The signature is not marked `partial`, so the theorem
    (`Fn.check_soundIn`) gives memory safety and termination under its entry, precondition,
    mapping and protection hypotheses. The signature states only that `x0` holds an integer, so it
    did not prove that the body returns 42. The body keeps its values in 32-bit stack stores.
    NoCompiler's syntax reference documents read-back only for an 8-byte store at a known stack
    offset; its checker source also keeps 4-byte `str`/`ldr` slots but not 1- or 2-byte slots or
    pairs of w registers through the stack. A variant whose signature stated the result 42
    (`concrete_body42.s`, archived) was not proved; that outcome is the coordinator's record (the
    run's output was not saved), and which access stopped it was not isolated.
  - Equivalence: `equiv prove --target aarch64 --kernel-only` of each LCB body against clang's
    `-O0` and `-O2` code compiled from Concrete's LLVM output for the same program, with the same
    kind of signature prepended, was accepted for all four pairs. For `answer.con` the proof is
    `total` (`infer_seconds` 1.3 and `kernel_seconds` 1.4 at both levels); for the
    checked-overflow trap program `trap.con` it is `total-left` (`infer_seconds` and
    `kernel_seconds` 12.4 and 13.4 at `-O0`, 10.9 and 12.1 at `-O2`). Both
    kinds require both bodies, LCB and clang, to pass the typed checker with non-`partial`
    signatures; `total-left` also proves `sigWeaker`, which discharges the right signature's entry
    precondition, so the theorem assumes only the left, LCB, signature's precondition
    (`equiv_of_sig_left` in `lean/NoCompiler/ISA/AArch64/Rel/SigPre.lean`). The reports gave mode
    `native` with `native_decide` axioms, so these equivalences are not kernel-checked; a
    kernel-only replay must succeed before Concrete relies on them. In v0.1.5 the global
    `--kernel-only` flag is removed before argument parsing and `equiv prove` takes its proof mode
    from its own `--kernel` option (`crates/nocompiler-rel/src/cli.rs`), which likely explains it;
    this was not rerun.
- **Plan: LLVM images through the LCB image (owner direction, R-0754).** Prove that the LCB image
  implements the source claim, prove the LLVM image of the same program equivalent to it, and
  conclude that the LLVM image implements the source claim without a proof about LLVM. The
  transfer counts only if the exact LLVM image gets every conclusion the LCB image gets (launch
  from its entry point, safety and allowed effects on every prefix, termination of every maximal
  run, inhabited launch and readiness): either a whole-image equivalence from the entry point
  that preserves effects on every observable prefix, or the body equivalence above composed
  through a proved linking lemma with direct checking of the LLVM image's start-up, runtime and
  trap path. The
  body equivalences above are evidence for the body part only. Equivalence alone is not
  correctness, since two backends can share a bug. A later demonstration, once a slice accepts
  input, is checked `u8` addition over all 65,536 input pairs: both images return the sum below
  256 and reach Concrete's overflow trap at or above it.
- **Bar audit (2026-12-08).** Codex and agy compared slice 0 with CakeML, CompCert, seL4
  translation validation, Vellvm, CertiCoq, Bedrock2/Rupicola, Fiat Crypto and SPARK. The
  largest gap was the final image. CakeML's proof reaches machine code and seL4's translation
  validation checks the compiled binary. Slice 0's proof ends at the `LCBInput` carrier on the
  LCB backend (`Concrete.Slice0EndToEnd.registered_refines`). The step to the image
  (`registered_lcb_image`) is conditional on named premises for LCB's lowering to assembly, the
  runtime and trap rendering, the assembler, the linker, image decoding, the loader and the ISA.
  On the LLVM backend, source-to-module refinement is not composed (ISS-0156) and the module
  semantics is an opaque premise. The [owner's decision](../decisions.md#decided-2026-12-09-final-image-checker)
  answers with R-0754 and R-0755. The audit also found that kernel replay
  (`scripts/proofs/kernel_replay.sh`) and the external re-checkers (`scripts/proofs/external.sh`)
  cover `ConcreteSpec` and `ConcreteSpecEvidence` but not the compiler library `Concrete` or
  `LeanCompilerBackend`. Extending external re-checking to those proof closures is planned under
  R-0702, and slice 0's closure plan already requires re-checking the final compiler theorem roots.

## 2026-12-08 digest

- **ADOPT — [Algebraic Properties of Integer Division for Compilers](https://arxiv.org/abs/2612.09449).**
  Quotient and remainder rewrites depend on the rounding convention and their guards.
  The [Lean package](https://github.com/zasdfgbnm/int-div) is Apache-2.0 and needs Mathlib.
  R-0753 restates and proves the needed truncating laws in core Lean under OD114.
- **ADOPT — [Garbage In, Verified Out: When the Verifier Is Wrong](https://arxiv.org/abs/2612.05155).**
  Six models made 10,090 person-level repairs to household travel-survey records to satisfy
  a verifier that computed speeds from the wrong column. We infer that a wrong refusal can
  send an LLM writer to repair correct code. R-0699 and R-0272 test over-refusal.
- **ADOPT (method) — [Who Checks the Model Checkers: Hardened Testing of TLA+ Tools](https://arxiv.org/abs/2612.06013).**
  FuzzTLA uses generated tests and differential verdicts to expose checker defects.
  R-0272 applies the method at each refusal boundary.
- **ADOPT (conditional) — [Alive2](https://github.com/AliveToolkit/alive2).**
  It checks LLVM IR transformations. R-0272 adds a nightly leg once the LLVM route optimizes
  (currently `-O0` in [Policy.lean](../../Concrete/Native/Policy.lean)) and a version compatible
  with the LLVM 21 pin in [flake.nix](../../flake.nix) is shown to exist. Alive2 is unverified.
  Its verdicts are analysis and never retire the LLVM premise.
- **STUDY — [End-to-End Verified Polyhedral Compilation](https://arxiv.org/abs/2612.08368) (PolCert).**
  It checks polyhedral transformations in a verified compilation chain. Compare with the
  adopted checker-first strategy R-0744 and the BIR validator R-0732.
- **STUDY — [Checking Tensor Index Transformations with Independent Contracts](https://arxiv.org/abs/2612.08140) (CIVIC).**
  CIVIC derives expected index mappings from source semantics and checks them against
  accesses recovered from compiler output. The paper makes no verification claim for the checker.
  For R-0744 and R-0732, define the expected result independently of the pass, from the spec
  semantics or an independent derivation. A proved validator can check an optimizer-supplied
  witness against that expectation. A witness that only restates the optimizer's claim establishes nothing.
- **STUDY — [Tacit Research](https://tacitresearch.com/blog/proved-faster-machine-code/).**
  An agent rewrites Arm64 and produces a Lean equivalence proof per function. Tacit reports
  an average whole-program speedup of 1.33× across unzip, ICU and libsignal. Compare the
  per-function approach with R-0744 and R-0732.
- **STUDY — [Mk v0.9.0 release notes](https://github.com/zerodayokay/Mk-Lang/releases/tag/v0.9.0).**
  Borrow information drives LLVM `!alias.scope` and `!noalias` metadata, an unmeasured
  precedent for the no-alias facts in R-0711.
- **STUDY — [Google DeepMind formal-papers](https://github.com/google-deepmind/formal-papers).**
  `@[megatheorem]` marks axiom-backed declarations. Tools such as `lake exe axioms` report
  theorem dependencies on those declarations. R-0694 owns this work in Slice 10.
  [slice0_trusted_base.sh](../../scripts/checks/compiler/slice0_trusted_base.sh)
  already covers the headline theorems.
- **STUDY — [CertiRocq](https://zoep.github.io/blog/2026/12/04/certirocq-verified-compiler/).**
  Its verified compiler is a model for composing the top-level verified-compilation theorem.
- **STUDY — [LeanExe](https://github.com/exaspec/leanexe).**
  Its verified executable artifacts from a Lean subset offer another model for composing that theorem.
- **STUDY — [Hyper Hoare Logic, Relationally (Extended version)](https://arxiv.org/abs/2612.08364).**
  Study its relational reasoning as internal Lean theory only. Its `∀` and `∃` stay out of
  contract syntax under OD117.
