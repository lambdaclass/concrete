# The Concrete Programming Language

[![CI](https://github.com/lambdaclass/concrete/actions/workflows/lean_action_ci.yml/badge.svg)](https://github.com/lambdaclass/concrete/actions/workflows/lean_action_ci.yml)
[![license](https://img.shields.io/github/license/lambdaclass/concrete)](LICENSE)

**Nothing hidden.** Concrete is a systems language explicit enough for AI to write and simple
enough for Lean 4 to prove. Its compiler is being proved correct in Lean 4, and a native binary is
called verified only when a Lean-proved checker accepts its exact bytes.

- **You see every cost.** No garbage collector and no hidden heap allocation. Heap memory comes only from allocators you pass in, and values that are not `Copy` are used exactly once.
- **You see every failure.** No exceptions, no undefined behaviour in safe code, no silent overflow. Every language trap is named, and every termination obligation is proved or explicitly permitted where it arises, with the permission reported to callers.
- **You see every power.** No ambient authority. Files, network and time need both a declared permission and a resource value, both granted from `main`; per-function reports of authority are planned.
- **You see every assumption.** `concrete facts` prints the compiler's theorem coverage and the premises it rests on. The trust report also lists what stays outside those premises, such as real OS fidelity.

> **Honest scope.** This is the design, and the compiler enforces it slice by slice. Today the
> proofs cover the first language slice (`main -> u8`, typed `u8` lets, checked `+`), under the
> assumptions the [trust report](docs/slice0/TRUST_REPORT.txt) lists. The registered proof reaches
> the LCB backend's input (LLVM's composition is still open); binding a build's files to its native image is in progress (R-0754). Each
> feature is marked when the compiler enforces it. The project's recorded goal statement is in the
> [decisions](docs/decisions.md#decided-project-core-statement).

## Who it is for

- **Systems programmers (C, Zig):** control of memory and layout without a garbage collector, and with undefined behaviour confined to code explicitly marked as trusted.
- **Rust developers:** linear ownership with references that are never returned or stored, so no lifetime annotations, plus effects and failure in the signature, not just memory safety.
- **People building with AI agents:** one way to write each thing, no implicit behaviour, language refusals that name the rule, and a compiler that reports which theorems and premises its claims rest on. An agent gets precise feedback; you get evidence instead of a promise.
- **Lean and formal-methods people:** the language's rules are Lean judgments, the compiler is written in Lean with its correctness proofs built alongside it, and the final theorems are re-checked by independent Lean kernels.
- **Security engineers and auditors:** authority is explicit, the premises in the proof's catalog are named and fingerprinted, and the goal is that the binary you ship is the binary that was checked.
- **Safety-critical and embedded teams:** bounded execution, named traps, termination evidence and stack-use facts as design targets, in the spirit of SPARK, with the compiler itself being brought inside the proof.
- **Compiler and verification researchers:** a pipeline being verified in the line of CakeML and CompCert, built checker-first, with differential testing, a wrong-compiler catalogue and an independent semantics alongside the proofs.

## Why Concrete?

Producing an implementation is becoming cheaper. Establishing what it must do,
what resources it may use, and why we should trust it remains difficult.

Concrete's direction is to make those obligations explicit: state the behavioral
contract, constrain ownership and authority, and attach evidence to the exact
implementation being checked. An implementation can change; the obligations it
must satisfy remain the basis for acceptance.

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
`LCBInput` from parsed source and gives no guarantee about runtime resource exhaustion.
No registered image claim binds a build's files to its native image on either backend. For LCB,
`Concrete.Slice0EndToEnd.registered_lcb_image` proves that the image of every build whose
handoff consumes the registered output exactly (`Concrete.Premises.RegistryLCBHandoffs`)
refines that output under named LCB-path premises. For LLVM, `Concrete.Chain.llvm_sourceImage`
relates a source program's observations, not its traces, to the modeled process of a build's
image. It takes as hypotheses source safety, the source-to-module behavioral correspondence that
no theorem proves yet (ISS-0156) and the named LLVM-path premises at an `LLVMInput` carrier. It
takes no build handoff, so it does not tie that carrier or image to the files a build writes. No
production native reference instantiates the premises of either theorem. The planned conditional claim
applies to the exact `llvm.exe` or `lcb.exe` bytes produced by the build for its target,
under the named backend, toolchain and execution premises. In Slice 0 it stays conditional for LLVM
images, which are not independently checked until
[Slice 1](docs/decisions.md#decided-2026-12-16-llvm-images-slice1). Real machine code and OS execution
remain outside the proved endpoints. The language specification remains provisional until the
Slice 11 Core freeze (`A2c`). See the [Slice 0 user page](docs/slice0/README.md#proof-boundary).

<!-- TODO-GENERATED: Update the proof status from the integrated Slice 0 claim registry used by concrete facts and replay. -->

## Where to read

- **Why Concrete exists and the rules it follows:** [docs/PHILOSOPHY.md](docs/PHILOSOPHY.md).
- **The language (PROPOSED, not normative until `A2c`):** [ConcreteSpec/](ConcreteSpec/) and its reading guide [ConcreteSpec/README.md](ConcreteSpec/README.md) (plus the browsable owner view generated by `scripts/spec/lean_site.sh`).
- **The compiler architecture:** [Concrete/README.md](Concrete/README.md) (Slice 0 pipeline, premises, and theorems; [the pipeline decision](docs/decisions.md#decided-project-pipeline-2026-11-06) summarizes it) and [docs/compiler/STAGE_INTERFACES.md](docs/compiler/STAGE_INTERFACES.md) (the frozen slice-indexed stage-interface contracts).
- **Decisions, and what waits for the owner:** [docs/decisions.md](docs/decisions.md).
- **Next work:** [ROADMAP.md](ROADMAP.md).
- **Proposals & compiler-architecture research:** [docs/proposals/](docs/proposals/), including [LANGUAGE_AND_COMPILER_ENHANCEMENTS.md](docs/proposals/LANGUAGE_AND_COMPILER_ENHANCEMENTS.md) (`R-0711`–`R-0727`) and the [frontier compiler architecture research series](docs/proposals/compiler-architecture/README.md) (`R-0730`–`R-0742`).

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
