# Research log

This is the home for research digests. Each entry records the external paper or tool we
considered, what it shows, our verdict (ADOPT, STUDY or REJECT) and why, and any roadmap row
it changed. The roadmap cites a paper only when a row's design depends on it.

## 2026-12-09 final-image checker

- **ADOPT (copy selected parts) — [NoCompiler](https://github.com/h5i-dev/NoCompiler) v0.1.5 (Apache-2.0, Lean 4.35.0).**
  A typed-assembly framework with Lean-proved checkers for memory safety and functional
  equivalence of machine code (RV64, AArch64, Thumb-2), bound to ELF bytes. The soundness
  proofs are substantive: the AArch64 function checker's acceptance is proved to give safe,
  terminating execution, and the ELF binding proves that the checked words are the mapped
  file bytes. Its high-assurance mode accepts only `propext`, `Classical.choice` and
  `Quot.sound`; the default CLI mode uses `native_decide` and therefore trusts Lean's
  compiler. Rust components only propose certificates that Lean re-checks. ISA semantics are
  tested against QEMU, Sail and LLVM, not proved. In our test on a CI server it built from
  source in about five minutes and proved its `sum` example in five to six seconds per
  function in kernel-only mode (about 2 GB peak). It has no proved x86-64 model, and its
  process model admits any exit code and does not record delivered bytes. R-0754 copies the
  AArch64 model, the ELF reader and binding proofs, the Linux system-call contract and
  reusable execution lemmas, and keeps Concrete's own target reference, effects and claim.
  This favours aarch64-linux as the first checked target.
- **Hands-on with Concrete output (2026-12-09).** On the aarch64-linux slice-0 bodies that
  Concrete's package build emits (`answer.con` and `trap.con`, LCB compatibility backend,
  internal labels renamed to `.L` locals and instructions unchanged), NoCompiler's typed
  checker proved memory safety and termination of `concrete_body` with only the standard
  axioms in about two seconds. Its typed checker does not carry values through stack slots,
  so it could not prove "returns 42" directly. Its equivalence prover did: the LCB body and
  clang's `-O0` and `-O2` code for the same program were proved equivalent (total, assuming
  the LCB signature) in 3 to 27 seconds, including the checked-overflow program. That run
  reported native mode (`native_decide` axioms) despite `--kernel-only`; kernel-only
  equivalence must be shown before Concrete relies on it.
- **Plan: LLVM output proved through LCB.** Prove that the LCB image implements the source
  semantics (R-0754), prove the LLVM image equivalent to the LCB image for every valid
  input, and conclude that the LLVM image implements the source semantics without proving
  LLVM. Equivalence alone is not correctness, since two backends can share a bug, and a
  partial equivalence needs termination separately. The next demonstration is checked `u8`
  addition over all 65,536 input pairs once a slice accepts arguments: both images return the
  sum below 256 and reach Concrete's overflow trap at or above it.
- **Bar audit (2026-12-08).** Codex and agy compared slice 0 with CakeML, CompCert, seL4
  translation validation, Vellvm, CertiCoq, Bedrock2/Rupicola, Fiat Crypto and SPARK. The
  largest gap was the final image: CakeML and seL4 reach checked machine code, while slice 0
  stops at named assembler, linker and loader premises. R-0754 records the owner's decision.
  The audit also found that the external checkers did not re-check the compiler's own proofs;
  that work extends `scripts/proofs/external.sh` to the `Concrete` library.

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
