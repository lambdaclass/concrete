# Research log

This is the home for research digests. Each entry records the external paper or tool we
considered, what it shows, our verdict (ADOPT, STUDY or REJECT) and why, and any roadmap row
it changed. The roadmap cites a paper only when a row's design depends on it.

## 2026-12-09 final-image checker

- **ADOPT (copy selected parts) — [NoCompiler](https://github.com/h5i-dev/NoCompiler) v0.1.5 (Apache-2.0, Lean 4.35.0, the toolchain Concrete pins).**
  A typed-assembly framework whose Lean checkers prove memory safety and functional equivalence
  of machine code for RV64 and AArch64, with experimental Thumb-2 equivalence that compares
  finished runs at the ABI level. What its proofs give, as its source states them:
  - The AArch64 function checker's soundness theorem (`Fn.check_soundIn`) gives safe execution
    that meets the function's signature and terminates, only for signatures not marked
    `partial` and under the entry, precondition, mapping (`Mapped`), protection (`Protected`)
    and callee-contract hypotheses. For a `partial` signature it gives no termination
    (`Fn.check_soundP`).
  - The ELF binding proves, for the restricted static ELF64 images its program-header reader
    accepts, that the checked code words are the bytes its modeled Linux loader maps executable
    (`LinuxA64.loaded`). It is a proof about that supported image path under modeled loading,
    not about the kernel's loader.
  - Kernel-only mode (`--kernel-only`) accepts only `propext`, `Classical.choice` and
    `Quot.sound`. The default native mode uses `native_decide` and `bv_decide` and trusts Lean's
    compiler and runtime.
  - For Lean-proved results, the Rust components only propose certificates that a Lean checker,
    proved sound, re-checks. Rust-only "checker-accepted" verdicts trust the Rust code, and so do
    the whole-binary image scans that a replacement proof keeps as `checked-by-tool` hypotheses
    unless `--kernel-scans` is given.
  - ISA semantics are tested, not proved. RV64 is tested against QEMU and Sail. The vendored
    DeepMind AArch64 model rests on upstream's differential tests (LLVM, Unicorn, Sail), and
    NoCompiler's small AArch64 extension layer and its Thumb-2 model are tested against QEMU and
    LLVM.
  - It has no x86-64 model. Its AArch64 Linux system-call contract admits `read`, `write`,
    `exit` and `exit_group`, records neither delivered bytes nor file descriptors, and lets the
    process exit with any status. Its RV64 model does record a trace of reads, writes and exit.

  We built it from source on a CI server in an exploratory run whose log is not archived, so we
  report no timings from it. R-0754 plans to copy the fitting parts (the DeepMind AArch64 model,
  the ELF reader and its binding proof, the system-call contract's interface and reusable
  execution lemmas) under the licence and trust-ban conditions it lists, and to keep Concrete's
  own target reference, process-effect model, source claim and certificate format. Reusing the
  AArch64 model is the reason aarch64-linux is proposed as the first checked target; the owner
  has not decided the first target.
- **Hands-on with Concrete output (2026-12-09).** Scope: the assembly text of the
  `concrete_body` function that Concrete's package build emits for the slice-0 programs
  `answer.con` and `trap.con` on aarch64-linux (LCB compatibility backend), with internal labels
  renamed to `.L` locals and instructions unchanged. These were function bodies, not linked
  images, so no ELF binding, start-up code or runtime was checked. In kernel-only mode,
  NoCompiler's typed checker proved memory safety and termination of the `answer.con` body
  under its signature hypotheses, using only the three standard axioms. Its typed checker does
  not carry values through stack slots, so it could not prove that the body returns 42. Its
  equivalence prover related each LCB body to clang's `-O0` and `-O2` code compiled from
  Concrete's LLVM output for the same program, including the checked-overflow trap program, as
  total equivalence under the LCB body's signature. That equivalence run reported native mode
  (`native_decide` axioms) although `--kernel-only` was passed, so these equivalences are not
  kernel-checked; a kernel-only replay must succeed before Concrete relies on them. The logs are
  not archived, so no timings are reported.
- **Plan: LLVM images through the LCB image (owner direction, R-0754).** Prove that the LCB image
  implements the source claim, prove the LLVM image of the same program equivalent to it on
  every valid input, and conclude that the LLVM image implements the source claim without a
  proof about LLVM. Equivalence alone is not correctness, since two backends can share a bug,
  and a partial equivalence needs a separate termination proof. A later demonstration, once a
  slice accepts input, is checked `u8` addition over all 65,536 input pairs: both images return
  the sum below 256 and reach Concrete's overflow trap at or above it.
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
