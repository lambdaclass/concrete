# Research log

This is the home for research digests. Each entry records the external paper or tool we
considered, what it shows, our verdict (ADOPT, STUDY or REJECT) and why, and any roadmap row
it changed. The roadmap cites a paper only when a row's design depends on it.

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
