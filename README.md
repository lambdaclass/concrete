# The Concrete Programming Language

[![CI](https://github.com/lambdaclass/concrete/actions/workflows/lean_action_ci.yml/badge.svg)](https://github.com/lambdaclass/concrete/actions/workflows/lean_action_ci.yml)
[![license](https://img.shields.io/github/license/lambdaclass/concrete)](LICENSE)

**The goal: Concrete is a fully proven systems programming language with no garbage collector,
where you can know everything a program does: what it does, what it may touch, whether it can fail
or stop, and what is proved about it.** The goal also requires every unproven step to be named as
an explicit assumption, never silently trusted.
This states the project's goal: each guarantee holds only as its evidence lands, compiler
correctness and program correctness need separate proofs, and native claims remain conditional on
their named assumptions ([decision](docs/decisions.md#decided-project-core-statement)).

Concrete’s design requires explicit ownership, authority, failure handling and termination evidence.
R-0575 owns the per-function report of these facts, their evidence and any unresolved obligations.
The current CLI supports `build`, `verify`, `verify-image`, `facts` and `help` (the installed one has
no `verify`); `concrete facts` prints the compiler's theorem
coverage and premises. On aarch64-linux, when `Concrete.toml` sets a stack limit, `concrete build`
publishes only images whose computed stack bound is within it; without the key, an image whose bound is
not established is still built and reported so. The other targets have no bound yet and refuse a manifest
that sets the limit. The manifest can also set the SSA checker's work limit. Per-function facts and other
project budgets are planned. [Facts report](docs/decisions.md#decided-project-facts-report) ·
[No hidden traps](docs/decisions.md#decided-project-no-hidden-traps).

## Why Concrete?

Producing an implementation is becoming cheaper. Establishing what it must do,
what resources it may use, and why we should trust it remains difficult.

Concrete's direction is to make those obligations explicit: state the behavioral
contract, constrain ownership and authority, and attach evidence to the exact
implementation being checked. An implementation can change; the obligations it
must satisfy remain the basis for acceptance.

That requires more than matching return values. Failure, mutation, external
actions and resource behavior can matter too. The scope of each claim and its
remaining assumptions must be visible. Understanding the specification and
checking that it captures the intended task remain engineering responsibilities.

| Question | Concrete's approach |
| --- | --- |
| Who owns this resource? | Linear ownership and scoped borrowing. |
| What authority does this operation require? | Capabilities declared in signatures. |
| What behavior must this implementation preserve? | Explicit contracts and semantic obligations. |
| Why should I accept this claim? | Distinct proof, test, runtime-check and assumption evidence. |

The long-term goal is verified compilation from source to native execution,
with evidence that can be composed and independently replayed. This is a target,
not a current guarantee.

**Status: early vertical slices.** `concrete build` runs the checked route of the registered
Slice 0 pipeline with LLVM and LCB backends. The current registered LCB proof reaches
`LCBInput` from the bytes `concrete build` reads and gives no guarantee about runtime resource exhaustion.
For an aarch64-linux LCB build with an image-validated receipt (`lcb.image-receipt`),
`Concrete.NativeImage.Receipt.issue_bytes_image` proves the step from the bytes `concrete build`
reads to the traced image, without the LCB-path premises. Compiled code produces and checks that receipt, so
every build `concrete build` publishes is *compiler-checked*: its guarantee also rests on the Lean compiler.
A build is *kernel-checked* only once `concrete verify`, the audit every release needs
([decision](docs/decisions.md#decided-2026-12-30-kernel-replay-release-audit)), accepts it: the Lean kernel then
checks that the exact `lcb.exe` passes the same checks (`Concrete.Native.Verify.lcbImage_sound`).
`concrete verify --compiled` repeats the checks in compiled code and says so. Every other image claim is conditional. For LCB,
`Concrete.Slice0EndToEnd.registered_lcb_image` proves that the image of every build whose
handoff consumes the registered output exactly (`Concrete.Premises.RegistryLCBHandoffs`)
refines that output under named LCB-path premises. For LLVM,
`Concrete.Slice0EndToEnd.registered_refines_llvm` proves that, under the LLVM printer premise,
every behavior the trusted interpretation of LLVM gives the exact two modules `concrete build`
writes is a behavior of the source program, and `Concrete.Slice0EndToEnd.registered_llvm_image`
relates the source program's observations, not its traces, to the modeled process of the image of
every build whose handoff consumes those modules (`Concrete.Premises.RegistryLLVMHandoffs`), under
the printer premise and the named LLVM-path premises. No
production native reference instantiates the premises of either theorem. The conditional claim
applies to the exact `llvm.exe` or `lcb.exe` bytes produced by the build for its target,
under the named backend, toolchain and execution premises. In Slice 0 it stays conditional for LLVM
images, which are not independently checked until
[Slice 1](docs/decisions.md#decided-2026-12-16-llvm-images-slice1). Real machine code and OS execution
remain outside the proved endpoints. The language specification remains provisional until the
Slice 11 Core freeze (`A2c`). See the [Slice 0 user page](docs/slice0/README.md#proof-boundary).

## Where to read

- **Why Concrete exists and the rules it follows:** [docs/PHILOSOPHY.md](docs/PHILOSOPHY.md).
- **The language (PROPOSED, not normative until `A2c`):** [ConcreteSpec/](ConcreteSpec/) and its
  reading guide [ConcreteSpec/README.md](ConcreteSpec/README.md) (plus the browsable owner view
  generated by `scripts/spec/lean_site.sh`).
- **The compiler architecture:** [Concrete/README.md](Concrete/README.md) (Slice 0 pipeline,
  premises, and theorems; [the pipeline decision](docs/decisions.md#decided-project-pipeline-2026-11-06)
  summarizes it) and [docs/compiler/STAGE_INTERFACES.md](docs/compiler/STAGE_INTERFACES.md) (the
  frozen slice-indexed stage-interface contracts).
- **Decisions, and what waits for the owner:** [docs/decisions.md](docs/decisions.md).
- **Next work:** [ROADMAP.md](ROADMAP.md).
- **Proposals & compiler-architecture research:** [docs/proposals/](docs/proposals/), including
  [LANGUAGE_AND_COMPILER_ENHANCEMENTS.md](docs/proposals/LANGUAGE_AND_COMPILER_ENHANCEMENTS.md)
  (`R-0711`–`R-0727`) and the [frontier compiler architecture research series](docs/proposals/compiler-architecture/README.md)
  (`R-0730`–`R-0742`).

A non-normative tutorial comes in phase C (R-0334).

## Where things are

| Path | What it is |
|---|---|
| [ROADMAP.md](ROADMAP.md) | The plan, in order. It decides nothing; the decisions below do. |
| [docs/PHILOSOPHY.md](docs/PHILOSOPHY.md) | What Concrete is for and the rules it follows. |
| [docs/decisions.md](docs/decisions.md) | The owner's recorded language decisions. |
| [docs/compiler/STAGE_INTERFACES.md](docs/compiler/STAGE_INTERFACES.md) | Frozen slice-indexed stage-interface contracts (`Concrete/Interfaces/`). |
| [docs/proposals/](docs/proposals/) | Proposals, design notes and compiler-architecture research awaiting owner decisions or later slices. |
| [ConcreteSpec/](ConcreteSpec/) | The specification: readable Lean with doc comments, examples and proofs. |
| [ConcreteSpecEvidence/](ConcreteSpecEvidence/) | Kernel-checked proof controls, diagnostics and conformance fixtures. |
| [Concrete/](Concrete/) | The new compiler built in Lean on top of `ConcreteSpec` ([Concrete/README.md](Concrete/README.md)). |
| [AGENTS.md](AGENTS.md) | How work is done and landed here (humans and agents alike). |
| [ISSUES.tsv](ISSUES.tsv) | Defects in the spec, proofs, CI and tooling, until the new bug ledger returns. |
| [RETENTION.tsv](RETENTION.tsv) | Where every asset of the old tree went, and when it may be deleted. |
| [legacy/](legacy/) | The old compiler and everything around it, frozen byte for byte. |

## What Concrete learns from

| Part of Concrete | Main precedent |
|---|---|
| Linear ownership, scoped borrows, capabilities in signatures | Austral |
| Mutable value semantics: mutation through scoped access, no returned or stored references | Hylo (formerly Val) |
| A small explicit language: no hidden control flow or allocation, allocators passed as parameters | Zig |
| Compiler-enforced safety culture and an explicit trusted boundary | Rust |
| Verified compilation: source behaviour carried down to the binary | CakeML and CompCert |
| Absence of run-time errors and the assurance workflow | SPARK, with Dafny and Why3 |
| Rules and proofs in one checked system; the implementation language | Lean 4 |

Smaller influences include Aeneas and Effekt. The full comparison, including what Concrete takes
from each and what it rejects, is archived in
[legacy/docs/project/INFLUENCES.md](legacy/docs/project/INFLUENCES.md).

## The old compiler

`legacy/` is a frozen snapshot of the old tree: it is never edited and never run here. The old
compiler is tag `legacy-compiler-final`; to use it, check that tag out in its own worktree. The
differential oracle is built from the tag, not from `legacy/` (`scripts/oracle/`). Assets the new
compiler still needs (programs, examples, std, the bug ledger, the site) stay archived in `legacy/`
until they migrate; [RETENTION.tsv](RETENTION.tsv) records each one.

## Building

Use the Nix release pinned in [the CI installer](.github/actions/install-nix/action.yml)
to run the flake locally.

```sh
nix develop -c lake build                  # specification and compiler library
nix develop -c lake build concrete         # CLI executable (.lake/build/bin/concrete)
```

Run the root checks from the repository root on a bounded Linux host. The
inventory gate imports `ConcreteSpec.Spec.Rules`, so prepare that target first,
as CI does.

```sh
nix develop .#gates --command bash --noprofile --norc -eo pipefail scripts/checks/lib/fetch_lake_packages.sh
LEAN_NUM_THREADS=4 nix develop --command lake build ConcreteSpec.Spec.Rules
LEAN_NUM_THREADS=4 nix develop --command bash scripts/checks/run.sh
```

## License

[Apache 2.0](LICENSE).
